"""HTTP server for the API container.

Each request becomes an HTTP API (payload format 2.0) event for
handler.lambda_handler, so the handler stays the same code the Lambda
version of this app runs. Kong strips the `/api` prefix before the request
gets here, so the routes are `/` (health) and the board's `/threads...`.

Environment:
  OIDC_ISSUER     issuer every token must carry (the Keycloak realm URL)
  OIDC_JWKS_URL   where the realm's signing keys are fetched from
  DB_*            read by handler.py
  OTEL_EXPORTER_OTLP_ENDPOINT  enables tracing when set (OTLP/HTTP)
  OTEL_SERVICE_NAME            service name, default webapp-api
"""

import functools
import json
import os
import signal
import sys
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import urlsplit

import jwt
from opentelemetry import propagate, trace
from opentelemetry.trace import SpanKind, Status, StatusCode

from handler import lambda_handler

PORT = 8080


def setup_tracing():
    """Installs the OTel SDK when an OTLP endpoint is configured.

    Without OTEL_EXPORTER_OTLP_ENDPOINT the global tracer provider stays the
    API's no-op one, so spans cost nothing and nothing is exported.
    """
    if not os.environ.get("OTEL_EXPORTER_OTLP_ENDPOINT"):
        return

    from opentelemetry.exporter.otlp.proto.http.trace_exporter import OTLPSpanExporter
    from opentelemetry.sdk.resources import Resource
    from opentelemetry.sdk.trace import TracerProvider
    from opentelemetry.sdk.trace.export import BatchSpanProcessor

    # Resource.create also reads OTEL_SERVICE_NAME and
    # OTEL_RESOURCE_ATTRIBUTES; the default name applies only when neither
    # sets one.
    defaults = {}
    if not os.environ.get("OTEL_SERVICE_NAME"):
        defaults["service.name"] = "webapp-api"
    provider = TracerProvider(resource=Resource.create(defaults))
    # The exporter appends /v1/traces to OTEL_EXPORTER_OTLP_ENDPOINT itself.
    provider.add_span_processor(BatchSpanProcessor(OTLPSpanExporter()))
    trace.set_tracer_provider(provider)


tracer = trace.get_tracer("webapp-api")


# The board's route templates, by the number of path segments.
_BOARD_ROUTES = {
    1: "/threads",
    2: "/threads/{id}",
    3: "/threads/{id}/replies",
    4: "/threads/{id}/replies/{id}",
}


def route_of(path):
    """The route template for a span name, such as `/threads/{id}`, so that
    the metrics have one series per route rather than one per post."""
    parts = path.strip("/").split("/")
    if parts[0] != "threads":
        return "/"
    return _BOARD_ROUTES.get(len(parts), "/threads/...")


def requires_auth(path):
    return path.strip("/").split("/")[0] == "threads"


@functools.lru_cache(maxsize=1)
def jwks_client():
    # PyJWKClient caches the key set and refetches it when a token names an
    # unknown key id, so Keycloak key rotation needs no restart.
    return jwt.PyJWKClient(os.environ["OIDC_JWKS_URL"], cache_keys=True)


def check_token(authorization):
    """Returns (claims, None) when the bearer token is valid, else
    (None, (status, message))."""
    issuer = os.environ.get("OIDC_ISSUER")
    if not issuer or not os.environ.get("OIDC_JWKS_URL"):
        return None, (503, "authentication not configured")

    scheme, _, token = (authorization or "").partition(" ")
    if scheme.lower() != "bearer" or not token.strip():
        return None, (401, "missing bearer token")

    try:
        key = jwks_client().get_signing_key_from_jwt(token.strip())
        # Keycloak's default audience is `account`, so only the signature,
        # expiry and issuer are checked.
        claims = jwt.decode(
            token.strip(),
            key.key,
            algorithms=["RS256"],
            issuer=issuer,
            options={"verify_aud": False},
        )
    except jwt.PyJWKClientConnectionError:
        return None, (503, "cannot fetch signing keys")
    except (jwt.InvalidTokenError, jwt.PyJWKClientError):
        return None, (401, "invalid token")
    # Who made the request, for the dashboard's signed-in users: Keycloak's
    # opaque user id, not the email address.
    if claims.get("sub"):
        trace.get_current_span().set_attribute("enduser.id", claims["sub"])
    return claims, None


def json_response(status, body):
    return {
        "statusCode": status,
        "headers": {"Content-Type": "application/json"},
        "body": json.dumps(body),
    }


def handle(method, raw_path, headers, body):
    """Routes one request and returns a handler-style response dict.

    `headers` is any mapping with case-insensitive .get (e.g. the
    http.server message object).
    """
    path = urlsplit(raw_path).path.rstrip("/") or "/"

    claims = None
    if requires_auth(path):
        claims, denied = check_token(headers.get("Authorization"))
        if denied is not None:
            status, message = denied
            response = json_response(status, {"error": message})
            if status == 401:
                response["headers"]["WWW-Authenticate"] = "Bearer"
            return response

    event = {
        "version": "2.0",
        "rawPath": path,
        "rawQueryString": urlsplit(raw_path).query,
        "headers": {k.lower(): v for k, v in headers.items()},
        "requestContext": {"http": {"method": method, "path": path}},
        "body": body,
        "isBase64Encoded": False,
    }
    if claims is not None:
        # Where API Gateway's JWT authorizer puts the verified claims.
        event["requestContext"]["authorizer"] = {"jwt": {"claims": claims}}
    try:
        return lambda_handler(event, None)
    except Exception as exc:  # noqa: BLE001 - never drop the connection
        return json_response(500, {"error": str(exc)})


class RequestHandler(BaseHTTPRequestHandler):
    # HTTP/1.1 lets Kong keep upstream connections alive; every response
    # sets Content-Length, which that requires.
    protocol_version = "HTTP/1.1"
    server_version = "webapp-api"

    def _serve(self):
        started = time.monotonic()
        path = urlsplit(self.path).path.rstrip("/") or "/"
        route = route_of(path)

        length = int(self.headers.get("Content-Length") or 0)
        body = self.rfile.read(length).decode("utf-8") if length else None

        with tracer.start_as_current_span(
            f"{self.command} {route}",
            context=propagate.extract(dict(self.headers.items())),
            kind=SpanKind.SERVER,
            attributes={
                "http.request.method": self.command,
                "http.route": route,
                "url.path": path,
            },
        ) as span:
            response = handle(self.command, self.path, self.headers, body)
            status = response["statusCode"]
            span.set_attribute("http.response.status_code", status)
            if status >= 500:
                span.set_status(Status(StatusCode.ERROR))

        payload = (response.get("body") or "").encode("utf-8")
        self.send_response(status)
        for name, value in (response.get("headers") or {}).items():
            self.send_header(name, value)
        self.send_header("Content-Length", str(len(payload)))
        self.end_headers()
        if payload and self.command != "HEAD":
            self.wfile.write(payload)

        elapsed_ms = (time.monotonic() - started) * 1000
        print(f"{self.command} {path} {status} {elapsed_ms:.1f}ms", flush=True)

    do_GET = do_POST = do_PUT = do_PATCH = do_DELETE = do_HEAD = _serve

    def log_message(self, format, *args):  # noqa: A002 - signature is fixed
        # The one line per request comes from _serve; keep only errors here.
        sys.stderr.write("%s - %s\n" % (self.address_string(), format % args))

    def log_request(self, code="-", size="-"):
        pass


def main():
    setup_tracing()
    server = ThreadingHTTPServer(("0.0.0.0", PORT), RequestHandler)
    # Kubernetes stops pods with SIGTERM: stop serving, then flush spans.
    signal.signal(
        signal.SIGTERM,
        lambda *_: threading.Thread(target=server.shutdown, daemon=True).start(),
    )
    print(f"listening on :{PORT}", flush=True)
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass
    finally:
        server.server_close()
        provider = trace.get_tracer_provider()
        if hasattr(provider, "shutdown"):
            provider.shutdown()


if __name__ == "__main__":
    main()
