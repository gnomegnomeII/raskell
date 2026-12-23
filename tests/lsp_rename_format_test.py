#!/usr/bin/env python3
import json
import os
import re
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BIN = os.path.join(ROOT, "rawhaskell-bin")


class Client:
    def __init__(self, proc):
        self.proc = proc

    def send(self, obj):
        body = json.dumps(obj).encode()
        self.proc.stdin.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        self.proc.stdin.flush()

    def read(self):
        header = b""
        while b"\r\n\r\n" not in header:
            ch = self.proc.stdout.read(1)
            if not ch:
                raise EOFError("server closed stdout")
            header += ch
        head, _, body = header.partition(b"\r\n\r\n")
        length = None
        for line in head.split(b"\r\n"):
            if line.lower().startswith(b"content-length:"):
                length = int(line.split(b":", 1)[1].strip())
        if length is None:
            raise ValueError("missing Content-Length")
        while len(body) < length:
            chunk = self.proc.stdout.read(length - len(body))
            if not chunk:
                raise EOFError("short body")
            body += chunk
        return json.loads(body)

    def request(self, req_id, method, params):
        self.send({"jsonrpc": "2.0", "id": req_id, "method": method, "params": params})
        while True:
            msg = self.read()
            if msg.get("id") == req_id:
                return msg

    def notify(self, method, params):
        self.send({"jsonrpc": "2.0", "method": method, "params": params})


def occurrence_positions(text, name):
    pat = re.compile(r"(?<![\w.?!])" + re.escape(name) + r"(?![\w.?!])")
    return [(i, m.start()) for i, line in enumerate(text.split("\n")) for m in pat.finditer(line)]


def main():
    proc = subprocess.Popen([BIN, "--lsp"], stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    c = Client(proc)
    try:
        init = c.request(1, "initialize", {"processId": None, "rootUri": None, "capabilities": {}})
        caps = init["result"]["capabilities"]
        assert caps.get("renameProvider") is True, caps
        assert caps.get("documentFormattingProvider") is True, caps
        c.notify("initialized", {})

        uri = "file:///rename.rhs"
        doc = ("fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)\n"
               "result = fib 10\n"
               "puts result\n")
        c.notify("textDocument/didOpen", {"textDocument": {"uri": uri, "languageId": "raskell", "version": 1, "text": doc}})

        renamed = c.request(2, "textDocument/rename",
                            {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 10}, "newName": "fibonacci"})
        edits = renamed["result"]["changes"][uri]
        expected = occurrence_positions(doc, "fib")
        got = [(e["range"]["start"]["line"], e["range"]["start"]["character"]) for e in edits]
        assert got == expected, (got, expected)
        assert all(e["newText"] == "fibonacci" for e in edits), edits
        assert all(e["range"]["end"]["character"] - e["range"]["start"]["character"] == 3 for e in edits), edits

        bad_name = c.request(3, "textDocument/rename",
                             {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 10}, "newName": "if"})
        assert bad_name["result"] is None, bad_name
        bad_ident = c.request(4, "textDocument/rename",
                              {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 10}, "newName": "2bad"})
        assert bad_ident["result"] is None, bad_ident
        not_defined = c.request(5, "textDocument/rename",
                                {"textDocument": {"uri": uri}, "position": {"line": 1, "character": 13}, "newName": "z"})
        assert not_defined["result"] is None, not_defined

        fmt_uri = "file:///format.rhs"
        messy = "x = 1\t \n\tputs x\t\n\n"
        c.notify("textDocument/didOpen", {"textDocument": {"uri": fmt_uri, "languageId": "raskell", "version": 1, "text": messy}})
        fmt = c.request(6, "textDocument/formatting", {"textDocument": {"uri": fmt_uri}, "options": {"tabSize": 2, "insertSpaces": True}})
        assert len(fmt["result"]) == 1, fmt
        edit = fmt["result"][0]
        assert edit["range"]["start"] == {"line": 0, "character": 0}, edit
        assert edit["range"]["end"] == {"line": 3, "character": 0}, edit
        assert edit["newText"] == "x = 1\n  puts x\n", repr(edit["newText"])

        clean_uri = "file:///clean.rhs"
        clean = "x = 1\n  puts x\n"
        c.notify("textDocument/didOpen", {"textDocument": {"uri": clean_uri, "languageId": "raskell", "version": 1, "text": clean}})
        fmt2 = c.request(7, "textDocument/formatting", {"textDocument": {"uri": clean_uri}, "options": {"tabSize": 2, "insertSpaces": True}})
        assert fmt2["result"][0]["newText"] == clean, fmt2
        assert fmt2["result"][0]["range"]["end"] == {"line": 2, "character": 0}, fmt2

        missing = c.request(8, "textDocument/formatting", {"textDocument": {"uri": "file:///nope.rhs"}, "options": {}})
        assert missing["result"] == [], missing

        shadow_uri = "file:///shadow.rhs"
        shadow = "foo = 1\nbar foo = foo + 1\n"
        c.notify("textDocument/didOpen", {"textDocument": {"uri": shadow_uri, "languageId": "raskell", "version": 1, "text": shadow}})
        shadow_rename = c.request(10, "textDocument/rename",
                                  {"textDocument": {"uri": shadow_uri}, "position": {"line": 0, "character": 0}, "newName": "baz"})
        shadow_got = [(e["range"]["start"]["line"], e["range"]["start"]["character"])
                      for e in shadow_rename["result"]["changes"][shadow_uri]]
        assert shadow_got == [(0, 0), (1, 4), (1, 10)], shadow_got

        shutdown = c.request(9, "shutdown", None)
        assert shutdown["result"] is None, shutdown
        c.notify("exit", None)
        assert proc.wait(timeout=10) == 0
    finally:
        if proc.poll() is None:
            proc.kill()
        err = proc.stderr.read().decode(errors="replace")
        if err:
            sys.stderr.write(err)

    print("ALL CHECKS PASSED")
    print("rename response:", json.dumps(renamed, separators=(",", ":")))
    print("formatting response:", json.dumps(fmt, separators=(",", ":")))


if __name__ == "__main__":
    main()
