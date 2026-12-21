import base64
import json
import os

import pg8000.native


def _get_connection():
    """Opens a new Postgres connection, or None if DB env vars aren't set."""
    host = os.environ.get("DB_HOST")
    if not host:
        return None

    return pg8000.native.Connection(
        user=os.environ["DB_USER"],
        password=os.environ["DB_PASSWORD"],
        host=host,
        port=int(os.environ.get("DB_PORT", "5432")),
        database=os.environ.get("DB_NAME", "postgres"),
    )


def _check_database():
    """Connects to Postgres and returns a short status string.

    Any failure (missing env vars, connection error, etc.) is caught so a
    database issue never turns this demo endpoint into a 500.
    """
    conn = None
    try:
        conn = _get_connection()
        if conn is None:
            return "not configured"
        conn.run("SELECT 1")
        return "connected"
    except Exception as exc:  # noqa: BLE001 - surface any failure as a status string
        return f"error: {exc}"
    finally:
        if conn is not None:
            conn.close()


TITLE_MAX = 100
BODY_MAX = 2000

# Runs on every board request rather than as a separate migration step, to
# keep this example's deploy pipeline simple. CREATE TABLE IF NOT EXISTS is
# idempotent, so this is safe (if wasteful at scale).
_SCHEMA = [
    """
    CREATE TABLE IF NOT EXISTS threads (
        id SERIAL PRIMARY KEY,
        title TEXT NOT NULL,
        body TEXT NOT NULL,
        author_id TEXT NOT NULL,
        author_name TEXT NOT NULL,
        created_at TIMESTAMPTZ NOT NULL DEFAULT now()
    )
    """,
    """
    CREATE TABLE IF NOT EXISTS replies (
        id SERIAL PRIMARY KEY,
        thread_id INTEGER NOT NULL REFERENCES threads (id) ON DELETE CASCADE,
        body TEXT NOT NULL,
        author_id TEXT NOT NULL,
        author_name TEXT NOT NULL,
        created_at TIMESTAMPTZ NOT NULL DEFAULT now()
    )
    """,
]


def _ensure_tables(conn):
    for statement in _SCHEMA:
        conn.run(statement)


def _json_response(status_code, body):
    return {
        "statusCode": status_code,
        "headers": {"Content-Type": "application/json"},
        "body": json.dumps(body),
    }


def _no_content():
    # 204 carries no body, so no Content-Type either.
    return {"statusCode": 204, "headers": {}, "body": ""}


def _author(row, offset):
    return {"id": row[offset], "name": row[offset + 1]}


def _row_to_summary(row):
    # id, title, author_id, author_name, created_at, reply_count, last_post_at
    return {
        "id": row[0],
        "title": row[1],
        "author": _author(row, 2),
        "created_at": row[4].isoformat(),
        "reply_count": row[5],
        "last_post_at": row[6].isoformat(),
    }


def _row_to_thread(row):
    # id, title, body, author_id, author_name, created_at
    return {
        "id": row[0],
        "title": row[1],
        "body": row[2],
        "author": _author(row, 3),
        "created_at": row[5].isoformat(),
    }


def _row_to_reply(row):
    # id, thread_id, body, author_id, author_name, created_at
    return {
        "id": row[0],
        "thread_id": row[1],
        "body": row[2],
        "author": _author(row, 3),
        "created_at": row[5].isoformat(),
    }


def _with_db(work):
    """Runs work(conn) on a fresh connection with the tables in place."""
    conn = _get_connection()
    if conn is None:
        return _json_response(503, {"error": "database not configured"})
    try:
        _ensure_tables(conn)
        return work(conn)
    except Exception as exc:  # noqa: BLE001 - surface any failure as a 500
        return _json_response(500, {"error": str(exc)})
    finally:
        conn.close()


def _parse_json(raw_body):
    try:
        payload = json.loads(raw_body or "{}")
    except json.JSONDecodeError:
        return None
    return payload if isinstance(payload, dict) else None


def _text(payload, field, limit):
    """The trimmed text of a required field, or an error message."""
    value = payload.get(field)
    if not isinstance(value, str) or not value.strip():
        return None, f"{field} is required"
    value = value.strip()
    if len(value) > limit:
        return None, f"{field} must be at most {limit} characters"
    return value, None


def _list_threads():
    def work(conn):
        rows = conn.run(
            "SELECT t.id, t.title, t.author_id, t.author_name, t.created_at, "
            "count(r.id), greatest(t.created_at, max(r.created_at)) AS last_post_at "
            "FROM threads t LEFT JOIN replies r ON r.thread_id = t.id "
            "GROUP BY t.id ORDER BY last_post_at DESC, t.id DESC"
        )
        return _json_response(200, {"threads": [_row_to_summary(row) for row in rows]})

    return _with_db(work)


def _create_thread(raw_body, user):
    payload = _parse_json(raw_body)
    if payload is None:
        return _json_response(400, {"error": "invalid JSON body"})
    title, error = _text(payload, "title", TITLE_MAX)
    if error:
        return _json_response(400, {"error": error})
    body, error = _text(payload, "body", BODY_MAX)
    if error:
        return _json_response(400, {"error": error})

    def work(conn):
        row = conn.run(
            "INSERT INTO threads (title, body, author_id, author_name) "
            "VALUES (:title, :body, :author_id, :author_name) "
            "RETURNING id, title, body, author_id, author_name, created_at",
            title=title,
            body=body,
            author_id=user["id"],
            author_name=user["name"],
        )[0]
        return _json_response(201, {"thread": _row_to_thread(row)})

    return _with_db(work)


def _get_thread(thread_id):
    def work(conn):
        rows = conn.run(
            "SELECT id, title, body, author_id, author_name, created_at FROM threads WHERE id = :id",
            id=thread_id,
        )
        if not rows:
            return _json_response(404, {"error": f"thread {thread_id} not found"})
        replies = conn.run(
            "SELECT id, thread_id, body, author_id, author_name, created_at "
            "FROM replies WHERE thread_id = :id ORDER BY id",
            id=thread_id,
        )
        return _json_response(
            200,
            {"thread": _row_to_thread(rows[0]), "replies": [_row_to_reply(row) for row in replies]},
        )

    return _with_db(work)


def _delete_owned(conn, table, row_id, user, what):
    """Deletes a row its author owns: 404 if it is not there, 403 if it is
    someone else's."""
    rows = conn.run(f"SELECT author_id FROM {table} WHERE id = :id", id=row_id)
    if not rows:
        return _json_response(404, {"error": f"{what} {row_id} not found"})
    if rows[0][0] != user["id"]:
        return _json_response(403, {"error": f"only the author can delete {what} {row_id}"})
    conn.run(f"DELETE FROM {table} WHERE id = :id", id=row_id)
    return _no_content()


def _delete_thread(thread_id, user):
    return _with_db(lambda conn: _delete_owned(conn, "threads", thread_id, user, "thread"))


def _create_reply(thread_id, raw_body, user):
    payload = _parse_json(raw_body)
    if payload is None:
        return _json_response(400, {"error": "invalid JSON body"})
    body, error = _text(payload, "body", BODY_MAX)
    if error:
        return _json_response(400, {"error": error})

    def work(conn):
        if not conn.run("SELECT 1 FROM threads WHERE id = :id", id=thread_id):
            return _json_response(404, {"error": f"thread {thread_id} not found"})
        row = conn.run(
            "INSERT INTO replies (thread_id, body, author_id, author_name) "
            "VALUES (:thread_id, :body, :author_id, :author_name) "
            "RETURNING id, thread_id, body, author_id, author_name, created_at",
            thread_id=thread_id,
            body=body,
            author_id=user["id"],
            author_name=user["name"],
        )[0]
        return _json_response(201, {"reply": _row_to_reply(row)})

    return _with_db(work)


def _delete_reply(reply_id, user):
    return _with_db(lambda conn: _delete_owned(conn, "replies", reply_id, user, "reply"))


def _user(event):
    """The signed-in user, from the claims of the verified token.

    server.py puts them where API Gateway's JWT authorizer does, so this is
    the same code on Lambda. None when the request carries no claims.
    """
    claims = (
        event.get("requestContext", {}).get("authorizer", {}).get("jwt", {}).get("claims") or {}
    )
    if not claims.get("sub"):
        return None
    name = claims.get("preferred_username") or claims.get("name") or claims.get("email") or claims["sub"]
    return {"id": claims["sub"], "name": name}


def _parse_id(raw, what):
    try:
        value = int(raw)
    except ValueError:
        return None, _json_response(400, {"error": f"invalid {what} id: '{raw}'"})
    if value <= 0:
        return None, _json_response(400, {"error": f"invalid {what} id: '{raw}'"})
    return value, None


def _not_allowed(method, path):
    return _json_response(405, {"error": f"{method} is not allowed on {path}"})


def _route_board(method, path, event):
    """Routes /threads...; returns None for any other path."""
    parts = path.strip("/").split("/")
    if parts[0] != "threads":
        return None

    user = _user(event)
    if user is None:
        return _json_response(401, {"error": "sign-in required"})

    if len(parts) == 1:
        if method == "GET":
            return _list_threads()
        if method == "POST":
            return _create_thread(_extract_body(event), user)
        return _not_allowed(method, path)

    thread_id, error = _parse_id(parts[1], "thread")
    if error:
        return error

    if len(parts) == 2:
        if method == "GET":
            return _get_thread(thread_id)
        if method == "DELETE":
            return _delete_thread(thread_id, user)
        return _not_allowed(method, path)

    if parts[2] != "replies" or len(parts) > 4:
        return _json_response(404, {"error": f"no route for {path}"})

    if len(parts) == 3:
        if method == "POST":
            return _create_reply(thread_id, _extract_body(event), user)
        return _not_allowed(method, path)

    reply_id, error = _parse_id(parts[3], "reply")
    if error:
        return error
    if method == "DELETE":
        return _delete_reply(reply_id, user)
    return _not_allowed(method, path)


def _extract_method_and_path(event):
    """Supports both the API Gateway REST (v1) proxy format and the HTTP API
    (v2, payload format 2.0) event format. server.py builds v2 events."""
    if "httpMethod" in event:
        return event.get("httpMethod", "GET"), event.get("path", "/")

    http = event.get("requestContext", {}).get("http", {})
    return http.get("method", "GET"), event.get("rawPath", "/")


def _extract_body(event):
    body = event.get("body")
    if body and event.get("isBase64Encoded"):
        body = base64.b64decode(body).decode("utf-8")
    return body


def lambda_handler(event, context):
    method, path = _extract_method_and_path(event)
    path = path.rstrip("/") or "/"

    response = _route_board(method, path, event)
    if response is not None:
        return response

    # Default: demo/health endpoint.
    response_body = {
        "message": "Hello from Lask API",
        "method": method,
        "path": path,
        "database": _check_database(),
    }
    return _json_response(200, response_body)
