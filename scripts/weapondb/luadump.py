"""Read the Lua table dumps in Quaggles/dcs-lua-datamine as Python data.

The files are data, not code, and are never run: each one is a single
assignment, `_G["a"]["b"] = { ... }`, written by the datamine's dumper. This
module parses just that subset of Lua: table constructors, strings, numbers,
booleans, nil, and the dumper's two extensions for shared tables, a label
before a table (`<12>{ ... }`) and a reference back to one (`<table 12>`).
A reference resolves to the labelled table when it has been read, else None.
"""
from __future__ import annotations

import re

_NUM = re.compile(r"-?(?:0[xX][0-9a-fA-F]+|(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?)")
_NAME = re.compile(r"[A-Za-z_][A-Za-z0-9_]*")
_ESC = {"n": "\n", "t": "\t", "r": "\r", "a": "\a", "b": "\b", "f": "\f",
        "v": "\v", "\\": "\\", '"': '"', "'": "'", "\n": "\n"}


class LuaDumpError(ValueError):
    pass


class _Parser:
    def __init__(self, text: str):
        self.s = text
        self.i = 0
        self.labels: dict[int, object] = {}

    def err(self, msg: str):
        line = self.s.count("\n", 0, self.i) + 1
        raise LuaDumpError(f"{msg} at line {line}")

    def ws(self):
        s, n = self.s, len(self.s)
        while self.i < n:
            c = s[self.i]
            if c in " \t\r\n":
                self.i += 1
            elif s.startswith("--", self.i):
                if s.startswith("--[[", self.i):
                    j = s.find("]]", self.i)
                    self.i = n if j < 0 else j + 2
                else:
                    j = s.find("\n", self.i)
                    self.i = n if j < 0 else j + 1
            else:
                break

    def peek(self) -> str:
        self.ws()
        return self.s[self.i] if self.i < len(self.s) else ""

    def expect(self, c: str):
        if self.peek() != c:
            self.err(f"expected {c!r}, got {self.s[self.i:self.i + 20]!r}")
        self.i += 1

    def string(self) -> str:
        q = self.s[self.i]
        self.i += 1
        out = []
        s = self.s
        while True:
            if self.i >= len(s):
                self.err("unterminated string")
            c = s[self.i]
            if c == q:
                self.i += 1
                return "".join(out)
            if c == "\\":
                self.i += 1
                e = s[self.i]
                if e.isdigit():
                    m = re.match(r"\d{1,3}", s[self.i:])
                    out.append(chr(int(m.group())))
                    self.i += len(m.group())
                    continue
                out.append(_ESC.get(e, e))
                self.i += 1
                continue
            out.append(c)
            self.i += 1

    def long_string(self) -> str:
        m = re.match(r"\[(=*)\[", self.s[self.i:])
        close = "]" + m.group(1) + "]"
        start = self.i + len(m.group())
        j = self.s.find(close, start)
        if j < 0:
            self.err("unterminated long string")
        self.i = j + len(close)
        return self.s[start:j]

    def value(self):
        c = self.peek()
        s = self.s
        if c == "{":
            return self.table()
        if c in "\"'":
            return self.string()
        if c == "[" and re.match(r"\[=*\[", s[self.i:]):
            return self.long_string()
        if c == "<":
            m = re.match(r"<(\d+)>", s[self.i:])
            if m:  # a labelled table
                self.i += len(m.group())
                t = self.table(label=int(m.group(1)))
                return t
            m = re.match(r"<table (\d+)>", s[self.i:])
            if m:
                self.i += len(m.group())
                return self.labels.get(int(m.group(1)))
            m = re.match(r"<[^>\n]*>", s[self.i:])
            if m:  # <function>, <userdata> and the like
                self.i += len(m.group())
                return None
            self.err("bad '<'")
        m = _NUM.match(s, self.i)
        if m and (c.isdigit() or c in "-."):
            self.i = m.end()
            t = m.group()
            if t.lower().startswith(("0x", "-0x")):
                return int(t, 16)
            v = float(t)
            return int(v) if re.fullmatch(r"-?\d+", t) else v
        m = _NAME.match(s, self.i)
        if m:
            w = m.group()
            self.i = m.end()
            if w == "true":
                return True
            if w == "false":
                return False
            if w == "nil":
                return None
            if w in ("inf", "nan"):
                return float(w)
            if w == "math" and s.startswith(".huge", self.i):
                self.i += 5
                return float("inf")
            return w  # a bare identifier: keep its name
        if s.startswith("-inf", self.i) or s.startswith("-nan", self.i):
            self.i += 4
            return float(s[self.i - 4:self.i])
        self.err(f"unexpected {s[self.i:self.i + 20]!r}")

    def table(self, label: int | None = None):
        self.expect("{")
        arr: list = []
        hsh: dict = {}
        if label is not None:
            self.labels[label] = hsh  # filled in below; refs inside see it
        while True:
            c = self.peek()
            if c == "}":
                self.i += 1
                break
            if c == "[" and not re.match(r"\[=*\[", self.s[self.i:]):
                self.i += 1
                k = self.value()
                self.expect("]")
                self.expect("=")
                hsh[k] = self.value()
            else:
                m = _NAME.match(self.s, self.i)
                after = self.s[m.end():m.end() + 3].lstrip() if m else ""
                if m and after.startswith("=") and not after.startswith("=="):
                    self.i = m.end()
                    self.expect("=")
                    hsh[m.group()] = self.value()
                else:
                    arr.append(self.value())
            if self.peek() in ",;":
                self.i += 1
        if not hsh:
            res = arr
        else:
            for n, v in enumerate(arr, 1):
                hsh.setdefault(n, v)
            res = hsh
        if label is not None:
            if isinstance(res, list):
                self.labels[label] = res
            # a dict label already points at hsh, which is res
        return res


def parse_file(text: str):
    """(path, value) for one datamine file: `_G["launcher"]["X"] = {...}`
    gives (["launcher", "X"], {...})."""
    p = _Parser(text)
    p.ws()
    m = re.match(r"_G((?:\[\s*(?:\"(?:[^\"\\]|\\.)*\"|\d+)\s*\])*)\s*=", p.s[p.i:])
    if not m:
        raise LuaDumpError("not a datamine assignment")
    keys = []
    for k in re.findall(r"\[\s*(\"(?:[^\"\\]|\\.)*\"|\d+)\s*\]", m.group(1)):
        keys.append(_Parser(k).string() if k.startswith('"') else int(k))
    p.i += len(m.group())
    return keys, p.value()
