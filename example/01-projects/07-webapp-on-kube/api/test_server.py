import http.client
import json
import os
import threading
import time
import unittest
from unittest.mock import MagicMock, patch

import jwt
from cryptography.hazmat.primitives.asymmetric import rsa

import server

ISSUER = "https://localhost:8443/auth/realms/webapp"
AUTH_ENV = {
    "OIDC_ISSUER": ISSUER,
    "OIDC_JWKS_URL": "http://keycloak.test/certs",
}
OK = {"statusCode": 200, "headers": {"Content-Type": "application/json"}, "body": "{}"}

PRIVATE_KEY = rsa.generate_private_key(public_exponent=65537, key_size=2048)
OTHER_KEY = rsa.generate_private_key(public_exponent=65537, key_size=2048)


def make_token(key=PRIVATE_KEY, **claims):
    payload = {"iss": ISSUER, "sub": "user-1", "aud": "account", "exp": int(time.time()) + 300}
    payload.update(claims)
    return jwt.encode(payload, key, algorithm="RS256", headers={"kid": "k1"})


def fake_jwks():
    """Stands in for PyJWKClient: always hands out PRIVATE_KEY's public half."""
    client = MagicMock()
    client.get_signing_key_from_jwt.return_value = MagicMock(key=PRIVATE_KEY.public_key())
    return client


@patch.dict(os.environ, AUTH_ENV)
@patch("server.jwks_client", fake_jwks)
class HandleTest(unittest.TestCase):
    def call(self, method, path, authorization=None):
        headers = {"Authorization": authorization} if authorization else {}
        return server.handle(method, path, headers, None)

    @patch("server.lambda_handler", return_value=OK)
    def test_health_needs_no_token(self, handler):
        response = self.call("GET", "/")
        self.assertEqual(response["statusCode"], 200)
        event = handler.call_args.args[0]
        self.assertEqual(event["rawPath"], "/")
        self.assertEqual(event["requestContext"]["http"]["method"], "GET")

    @patch("server.lambda_handler", return_value=OK)
    def test_threads_without_token_is_401(self, handler):
        response = self.call("GET", "/threads")
        self.assertEqual(response["statusCode"], 401)
        self.assertEqual(json.loads(response["body"])["error"], "missing bearer token")
        self.assertEqual(response["headers"]["WWW-Authenticate"], "Bearer")
        handler.assert_not_called()

    @patch("server.lambda_handler", return_value=OK)
    def test_thread_by_id_without_token_is_401(self, handler):
        response = self.call("DELETE", "/threads/1")
        self.assertEqual(response["statusCode"], 401)
        handler.assert_not_called()

    @patch("server.lambda_handler", return_value=OK)
    def test_valid_token_reaches_handler(self, handler):
        response = self.call("GET", "/threads/", f"Bearer {make_token(preferred_username='alice')}")
        self.assertEqual(response["statusCode"], 200)
        event = handler.call_args.args[0]
        self.assertEqual(event["rawPath"], "/threads")
        claims = event["requestContext"]["authorizer"]["jwt"]["claims"]
        self.assertEqual((claims["sub"], claims["preferred_username"]), ("user-1", "alice"))

    @patch("server.lambda_handler", return_value=OK)
    def test_health_gets_no_claims(self, handler):
        self.call("GET", "/", f"Bearer {make_token()}")
        self.assertNotIn("authorizer", handler.call_args.args[0]["requestContext"])

    @patch("server.lambda_handler", return_value=OK)
    def test_valid_token_names_the_user_on_the_span(self, handler):
        span = MagicMock()
        with patch("server.trace.get_current_span", return_value=span):
            self.call("GET", "/threads", f"Bearer {make_token(sub='user-42')}")
        span.set_attribute.assert_called_once_with("enduser.id", "user-42")

    @patch("server.lambda_handler", return_value=OK)
    def test_query_string_is_split_off(self, handler):
        self.call("GET", "/threads?limit=5", f"Bearer {make_token()}")
        event = handler.call_args.args[0]
        self.assertEqual(event["rawPath"], "/threads")
        self.assertEqual(event["rawQueryString"], "limit=5")

    @patch("server.lambda_handler", return_value=OK)
    def test_rejected_tokens(self, handler):
        cases = {
            "wrong issuer": make_token(iss="https://localhost:9443/auth/realms/webapp"),
            "expired": make_token(exp=int(time.time()) - 60),
            "wrong key": make_token(key=OTHER_KEY),
            "garbage": "not-a-jwt",
        }
        for name, token in cases.items():
            with self.subTest(name):
                response = self.call("GET", "/threads", f"Bearer {token}")
                self.assertEqual(response["statusCode"], 401)
        handler.assert_not_called()

    @patch("server.lambda_handler", return_value=OK)
    def test_non_bearer_scheme_is_401(self, handler):
        response = self.call("GET", "/threads", f"Basic {make_token()}")
        self.assertEqual(response["statusCode"], 401)
        handler.assert_not_called()

    @patch("server.lambda_handler", return_value=OK)
    def test_unconfigured_auth_fails_closed(self, handler):
        with patch.dict(os.environ, {"OIDC_ISSUER": ""}):
            response = self.call("GET", "/threads", f"Bearer {make_token()}")
        self.assertEqual(response["statusCode"], 503)
        handler.assert_not_called()

    @patch("server.lambda_handler", side_effect=RuntimeError("boom"))
    def test_handler_crash_is_500(self, _handler):
        response = self.call("GET", "/")
        self.assertEqual(response["statusCode"], 500)
        self.assertEqual(json.loads(response["body"])["error"], "boom")


class RouteTest(unittest.TestCase):
    def test_route_of(self):
        self.assertEqual(server.route_of("/"), "/")
        self.assertEqual(server.route_of("/anything"), "/")
        self.assertEqual(server.route_of("/threads"), "/threads")
        self.assertEqual(server.route_of("/threads/42"), "/threads/{id}")
        self.assertEqual(server.route_of("/threads/42/replies"), "/threads/{id}/replies")
        self.assertEqual(server.route_of("/threads/42/replies/7"), "/threads/{id}/replies/{id}")
        self.assertEqual(server.route_of("/threads/1/2/3/4"), "/threads/...")

    def test_requires_auth(self):
        self.assertFalse(server.requires_auth("/"))
        self.assertFalse(server.requires_auth("/threadsx"))
        self.assertTrue(server.requires_auth("/threads"))
        self.assertTrue(server.requires_auth("/threads/1/replies"))


@patch.dict(os.environ, AUTH_ENV)
@patch.dict(os.environ, {"DB_HOST": ""})
@patch("server.jwks_client", fake_jwks)
class ServerTest(unittest.TestCase):
    """Runs the real HTTP server on a loopback port."""

    def setUp(self):
        self.httpd = server.ThreadingHTTPServer(("127.0.0.1", 0), server.RequestHandler)
        threading.Thread(target=self.httpd.serve_forever, daemon=True).start()
        self.addCleanup(self.httpd.server_close)
        self.addCleanup(self.httpd.shutdown)

    def request(self, method, path, headers=None, body=None):
        conn = http.client.HTTPConnection("127.0.0.1", self.httpd.server_address[1], timeout=5)
        self.addCleanup(conn.close)
        conn.request(method, path, body=body, headers=headers or {})
        response = conn.getresponse()
        return response.status, response.read()

    def test_health_reports_database_not_configured(self):
        status, body = self.request("GET", "/")
        self.assertEqual(status, 200)
        self.assertEqual(json.loads(body)["database"], "not configured")

    def test_threads_needs_token(self):
        status, body = self.request("GET", "/threads")
        self.assertEqual(status, 401)
        self.assertIn("error", json.loads(body))

    def test_post_with_token_reaches_handler(self):
        # With no database the handler answers 503 after validating input.
        status, body = self.request(
            "POST",
            "/threads",
            headers={"Authorization": f"Bearer {make_token()}", "Content-Type": "application/json"},
            body=json.dumps({"title": "Hello", "body": "First post"}),
        )
        self.assertEqual(status, 503)
        self.assertEqual(json.loads(body)["error"], "database not configured")


if __name__ == "__main__":
    unittest.main()
