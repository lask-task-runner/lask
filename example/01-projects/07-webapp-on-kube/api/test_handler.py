import json
import os
import unittest
from datetime import datetime, timezone
from unittest.mock import MagicMock, patch

from handler import lambda_handler

DB_ENV = {"DB_HOST": "db.example.com", "DB_USER": "u", "DB_PASSWORD": "p", "DB_NAME": "d"}


ALICE = {"sub": "alice-id", "preferred_username": "alice"}
BOB = {"sub": "bob-id", "preferred_username": "bob"}
SCHEMA = [None, None]  # the two CREATE TABLE IF NOT EXISTS
T1 = datetime(2024, 1, 1, tzinfo=timezone.utc)
T2 = datetime(2024, 1, 2, tzinfo=timezone.utc)


def v2_event(method, path, body=None, claims=ALICE):
    """A Lambda Function URL (payload format 2.0) style event, with the
    claims where API Gateway's JWT authorizer puts them."""
    event = {
        "requestContext": {"http": {"method": method}},
        "rawPath": path,
    }
    if claims is not None:
        event["requestContext"]["authorizer"] = {"jwt": {"claims": claims}}
    if body is not None:
        event["body"] = body
    return event


def with_db(*results):
    """Patches the DB connection to answer each conn.run in turn, after the
    schema statements. Returns the patcher and the mock connection."""
    conn = MagicMock()
    conn.run.side_effect = [*SCHEMA, *results]
    return patch("handler.pg8000.native.Connection", return_value=conn), conn


def call(method, path, body=None, claims=ALICE):
    response = lambda_handler(v2_event(method, path, body, claims), None)
    parsed = json.loads(response["body"]) if response["body"] else None
    return response["statusCode"], parsed


class HealthEndpointTest(unittest.TestCase):
    def test_reports_request_information_from_v2_event(self):
        response = lambda_handler(v2_event("GET", "/"), None)

        self.assertEqual(response["statusCode"], 200)
        self.assertEqual(response["headers"]["Content-Type"], "application/json")
        self.assertEqual(
            json.loads(response["body"]),
            {
                "message": "Hello from Lask API",
                "method": "GET",
                "path": "/",
                "database": "not configured",
            },
        )

    def test_reports_request_information_from_v1_event(self):
        # Backward compatibility with the API Gateway REST (v1) proxy format.
        response = lambda_handler({"httpMethod": "PUT", "path": "/settings"}, None)

        body = json.loads(response["body"])
        self.assertEqual(body["method"], "PUT")
        self.assertEqual(body["path"], "/settings")

    def test_uses_defaults_for_empty_event(self):
        response = lambda_handler({}, None)

        self.assertEqual(
            json.loads(response["body"]),
            {
                "message": "Hello from Lask API",
                "method": "GET",
                "path": "/",
                "database": "not configured",
            },
        )

    @patch.dict(os.environ, DB_ENV)
    @patch("handler.pg8000.native.Connection")
    def test_reports_connected_when_database_is_reachable(self, mock_connection_cls):
        mock_conn = MagicMock()
        mock_connection_cls.return_value = mock_conn

        response = lambda_handler(v2_event("GET", "/"), None)

        body = json.loads(response["body"])
        self.assertEqual(body["database"], "connected")
        mock_conn.run.assert_called_once_with("SELECT 1")
        mock_conn.close.assert_called_once()

    @patch.dict(os.environ, DB_ENV)
    @patch("handler.pg8000.native.Connection", side_effect=RuntimeError("connection refused"))
    def test_reports_error_when_database_is_unreachable(self, mock_connection_cls):
        response = lambda_handler(v2_event("GET", "/"), None)

        body = json.loads(response["body"])
        self.assertEqual(body["database"], "error: connection refused")


@patch.dict(os.environ, DB_ENV)
class ThreadsTest(unittest.TestCase):
    def test_lists_threads_with_reply_counts(self):
        patcher, conn = with_db([[1, "Hello", "alice-id", "alice", T1, 2, T2]])
        with patcher:
            status, body = call("GET", "/threads")
        self.assertEqual(status, 200)
        self.assertEqual(
            body,
            {"threads": [{
                "id": 1, "title": "Hello", "author": {"id": "alice-id", "name": "alice"},
                "created_at": T1.isoformat(), "reply_count": 2, "last_post_at": T2.isoformat(),
            }]},
        )
        conn.close.assert_called_once()

    def test_creates_a_thread_as_the_signed_in_user(self):
        patcher, conn = with_db([[1, "Hello", "First post", "alice-id", "alice", T1]])
        with patcher:
            status, body = call("POST", "/threads", json.dumps({"title": " Hello ", "body": "First post"}))
        self.assertEqual(status, 201)
        self.assertEqual(body["thread"]["author"], {"id": "alice-id", "name": "alice"})
        self.assertEqual(
            conn.run.call_args.kwargs,
            {"title": "Hello", "body": "First post", "author_id": "alice-id", "author_name": "alice"},
        )

    def test_rejects_bad_thread_input(self):
        cases = {
            "invalid JSON body": "not json",
            "title is required": json.dumps({"body": "x"}),
            "body is required": json.dumps({"title": "x", "body": "   "}),
            "title must be at most 100 characters": json.dumps({"title": "x" * 101, "body": "x"}),
            "body must be at most 2000 characters": json.dumps({"title": "x", "body": "x" * 2001}),
        }
        for error, raw in cases.items():
            with self.subTest(error):
                status, body = call("POST", "/threads", raw)
                self.assertEqual(status, 400)
                self.assertEqual(body["error"], error)

    def test_shows_a_thread_with_its_replies(self):
        patcher, _ = with_db(
            [[1, "Hello", "First post", "alice-id", "alice", T1]],
            [[5, 1, "Welcome", "bob-id", "bob", T2]],
        )
        with patcher:
            status, body = call("GET", "/threads/1")
        self.assertEqual(status, 200)
        self.assertEqual(body["thread"]["body"], "First post")
        self.assertEqual(
            body["replies"],
            [{"id": 5, "thread_id": 1, "body": "Welcome", "author": {"id": "bob-id", "name": "bob"},
              "created_at": T2.isoformat()}],
        )

    def test_a_missing_thread_is_404(self):
        patcher, _ = with_db([])
        with patcher:
            status, body = call("GET", "/threads/9")
        self.assertEqual(status, 404)
        self.assertIn("9", body["error"])

    def test_the_author_deletes_a_thread(self):
        patcher, conn = with_db([["alice-id"]], None)
        with patcher:
            status, body = call("DELETE", "/threads/1")
        self.assertEqual(status, 204)
        self.assertIsNone(body)
        self.assertTrue(conn.run.call_args.args[0].startswith("DELETE FROM threads"))

    def test_someone_else_cannot_delete_a_thread(self):
        patcher, conn = with_db([["alice-id"]])
        with patcher:
            status, body = call("DELETE", "/threads/1", claims=BOB)
        self.assertEqual(status, 403)
        self.assertIn("author", body["error"])
        self.assertFalse(any(c.args[0].startswith("DELETE") for c in conn.run.call_args_list))


@patch.dict(os.environ, DB_ENV)
class RepliesTest(unittest.TestCase):
    def test_replies_to_a_thread(self):
        patcher, conn = with_db([[1]], [[5, 1, "Welcome", "bob-id", "bob", T2]])
        with patcher:
            status, body = call("POST", "/threads/1/replies", json.dumps({"body": "Welcome"}), claims=BOB)
        self.assertEqual(status, 201)
        self.assertEqual(body["reply"]["author"]["name"], "bob")
        self.assertEqual(conn.run.call_args.kwargs["thread_id"], 1)

    def test_replying_to_a_missing_thread_is_404(self):
        patcher, _ = with_db([])
        with patcher:
            status, _ = call("POST", "/threads/9/replies", json.dumps({"body": "Hi"}))
        self.assertEqual(status, 404)

    def test_an_empty_reply_is_400(self):
        status, body = call("POST", "/threads/1/replies", json.dumps({"body": ""}))
        self.assertEqual(status, 400)
        self.assertEqual(body["error"], "body is required")

    def test_the_author_deletes_a_reply(self):
        patcher, _ = with_db([["bob-id"]], None)
        with patcher:
            status, _ = call("DELETE", "/threads/1/replies/5", claims=BOB)
        self.assertEqual(status, 204)

    def test_someone_else_cannot_delete_a_reply(self):
        patcher, _ = with_db([["bob-id"]])
        with patcher:
            status, _ = call("DELETE", "/threads/1/replies/5")
        self.assertEqual(status, 403)

    def test_a_missing_reply_is_404(self):
        patcher, _ = with_db([])
        with patcher:
            status, _ = call("DELETE", "/threads/1/replies/5")
        self.assertEqual(status, 404)


class BoardRoutingTest(unittest.TestCase):
    def test_needs_the_signed_in_user(self):
        status, body = call("GET", "/threads", claims=None)
        self.assertEqual(status, 401)
        self.assertEqual(body["error"], "sign-in required")

    def test_the_name_falls_back_to_the_user_id(self):
        with patch.dict(os.environ, DB_ENV):
            patcher, conn = with_db([[1, "T", "B", "x-id", "x-id", T1]])
            with patcher:
                call("POST", "/threads", json.dumps({"title": "T", "body": "B"}), claims={"sub": "x-id"})
        self.assertEqual(conn.run.call_args.kwargs["author_name"], "x-id")

    def test_bad_ids_are_400(self):
        for path in ["/threads/abc", "/threads/0", "/threads/1/replies/x"]:
            with self.subTest(path):
                status, _ = call("DELETE", path)
                self.assertEqual(status, 400)

    def test_unknown_board_paths_are_404(self):
        for path in ["/threads/1/likes", "/threads/1/replies/2/x"]:
            with self.subTest(path):
                status, _ = call("GET", path)
                self.assertEqual(status, 404)

    def test_other_methods_are_405(self):
        for method, path in [("PUT", "/threads"), ("PATCH", "/threads/1"),
                             ("GET", "/threads/1/replies"), ("GET", "/threads/1/replies/2")]:
            with self.subTest(f"{method} {path}"):
                status, _ = call(method, path)
                self.assertEqual(status, 405)

    def test_returns_503_when_database_is_not_configured(self):
        status, body = call("GET", "/threads")
        self.assertEqual(status, 503)
        self.assertEqual(body["error"], "database not configured")

    def test_ignores_a_trailing_slash(self):
        with patch.dict(os.environ, DB_ENV):
            patcher, _ = with_db([])
            with patcher:
                status, _ = call("GET", "/threads/")
        self.assertEqual(status, 200)


if __name__ == "__main__":
    unittest.main()
