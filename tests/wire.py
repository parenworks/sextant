"""Small blocking protocol peer. Run tests under a process timeout."""
import json
import socket
import time


class Peer:
    def __init__(self, reader, writer):
        self.reader, self.writer = reader, writer
        self.sequence = 0
        self.events = []
        self.last_dap_seq = 0

    @classmethod
    def connect(cls, port):
        deadline = time.monotonic() + 12
        while True:
            try:
                conn = socket.create_connection(("127.0.0.1", port), timeout=10)
                return cls(conn.makefile("rb"), conn.makefile("wb"))
            except ConnectionRefusedError:
                if time.monotonic() >= deadline:
                    raise
                time.sleep(.02)

    def send(self, message):
        body = json.dumps(message, ensure_ascii=False).encode()
        self.writer.write(f"Content-Length: {len(body)}\r\n\r\n".encode() + body)
        self.writer.flush()

    def read(self):
        headers = {}
        while (line := self.reader.readline()) not in (b"\r\n", b"\n"):
            assert line, "unexpected EOF"
            key, value = line.decode().split(":", 1)
            headers[key.lower()] = value.strip()
        return json.loads(self.reader.read(int(headers["content-length"])))

    def lsp(self, method, params=None, notify=False):
        msg = dict(jsonrpc="2.0", method=method)
        if params is not None:
            msg["params"] = params
        if not notify:
            self.sequence += 1
            msg["id"] = self.sequence
        self.send(msg)
        if not notify:
            while True:
                reply = self.read()
                assert reply["jsonrpc"] == "2.0", reply
                if "method" in reply:
                    self.events.append(reply)
                    if "id" in reply:
                        self.send(dict(jsonrpc="2.0", id=reply["id"], result=None))
                else:
                    assert reply["id"] == self.sequence and "result" in reply, reply
                    return reply["result"]

    def receive_dap(self):
        reply = self.read()
        assert reply["seq"] > self.last_dap_seq, reply
        self.last_dap_seq = reply["seq"]
        if reply["type"] == "event":
            self.events.append(reply)
        return reply

    def dap(self, command, *, fails=False, **args):
        self.sequence += 1
        self.send(dict(type="request", command=command, arguments=args, seq=self.sequence))
        while (reply := self.receive_dap())["type"] == "event":
            pass
        assert reply["type"] == "response" and reply["request_seq"] == self.sequence, reply
        assert reply["command"] == command and reply["success"] is not fails, reply
        return reply.get("body", {})

    def event(self, name):
        while True:
            for i, event in enumerate(self.events):
                if event.get("event") == name:
                    return self.events.pop(i).get("body", {})
            assert self.receive_dap()["type"] == "event"
