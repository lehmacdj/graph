"""Pretends to be the parts of Cloudflare's API that ./test needs.

fake-cloudflare.py <directory>: writes its port to <directory>/port and each
request to <directory>/requests. If <directory>/fail begins with a method and
the end of a path, such as "POST tokens", it refuses that request.
"""
import json
import pathlib
import sys
import urllib.parse
from http.server import BaseHTTPRequestHandler, HTTPServer

HERE = pathlib.Path(sys.argv[1])
SCOPE = "com.cloudflare.edge.r2.bucket"
GROUPS = [
    {"id": "admin", "name": "Workers R2 Storage Write",
     "scopes": ["com.cloudflare.api.account"]},
    {"id": "read", "name": "Workers R2 Storage Bucket Item Read",
     "scopes": [SCOPE]},
    {"id": "write", "name": "Workers R2 Storage Bucket Item Write",
     "scopes": [SCOPE]},
    {"id": "other", "name": "Workers R2 Storage Bucket Item Write",
     "scopes": ["com.cloudflare.api.account"]},
]
buckets, tokens = {}, {}


class Handler(BaseHTTPRequestHandler):
    def answer(self):
        url = urllib.parse.urlsplit(self.path)
        query = dict(urllib.parse.parse_qsl(url.query))
        # /accounts/<account>/...
        parts = url.path.strip("/").split("/")[2:]
        with open(HERE / "requests", "a") as log:
            print(self.command, "/".join(parts), url.query, file=log)
        length = int(self.headers.get("Content-Length") or 0)
        body = json.loads(self.rfile.read(length) or b"{}")
        fail = HERE / "fail"
        if fail.exists():
            method, end = fail.read_text().split()
            if self.command == method and url.path.endswith(end):
                return self.send(400, None)
        result = self.result(parts, query, body)
        self.send(200 if result is not None else 404, result)

    def result(self, parts, query, body):
        method = self.command
        if parts == ["tokens", "permission_groups"]:
            return [g for g in GROUPS if query["scope"] in g["scopes"]]
        if parts == ["tokens"] and method == "GET":
            page, size = int(query.get("page", 1)), int(query.get("per_page", 20))
            listed = [t for t in tokens.values() if t]
            return listed[(page - 1) * size:page * size]
        if parts == ["tokens"]:
            id = f"token{len(tokens) + 1:04}"
            tokens[id] = {"id": id, "status": "active", **body}
            # Only this answer has the value.
            return {**tokens[id], "value": f"value-of-{id}"}
        if parts[0] == "tokens":
            token = tokens.get(parts[1])
            if token and method == "PUT":
                token.update(body)
            if token and method == "DELETE":
                tokens[parts[1]] = None
                return {"id": parts[1]}
            return token
        if parts[-1] == "managed":
            return {"bucketId": "id", "domain": "pub.r2.dev",
                    "enabled": body.get("enabled", False)}
        if parts == ["r2", "buckets"] and method == "GET":
            return {"buckets": [b for name, b in buckets.items()
                                if query["name_contains"] in name]}
        if parts == ["r2", "buckets"]:
            buckets[body["name"]] = {
                "name": body["name"], "jurisdiction": "default",
                "location": "ENAM", "storage_class": "Standard",
                "creation_date": "2026-12-27T00:00:00Z"}
            return buckets[body["name"]]
        if len(parts) > 3 and parts[3] == "objects" and method == "GET":
            return []
        if len(parts) > 3:
            # The job that empties the test bucket.
            return {"id": "job", "status": "COMPLETED",
                    "prefixDelete": {"deletedObjects": 0}}
        if method == "DELETE":
            return {} if buckets.pop(parts[2], None) else None
        return buckets.get(parts[2])

    def send(self, status, result):
        errors = [] if status == 200 else [{"code": status, "message": "no"}]
        data = json.dumps({"success": status == 200, "errors": errors,
                           "messages": [], "result": result},
                          separators=(",", ":")).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    do_GET = do_POST = do_PUT = do_PATCH = do_DELETE = answer

    def log_message(self, *_):
        pass


server = HTTPServer(("127.0.0.1", 0), Handler)
(HERE / "port").write_text(str(server.server_port))
server.serve_forever()
