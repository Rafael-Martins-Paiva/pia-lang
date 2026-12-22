#!/usr/bin/env python3
"""End-to-end DAP test for `pia debug`.

Drives the adapter over stdio: initialize, launch a small program
with a breakpoint inside a loop, verify the stopped event and
stack frame, continue through the remaining hits, and check the
program output arrives as a DAP output event before termination.

Usage: dap_test.py <path-to-pia-executable>
Prints DAP_TEST_OK and exits 0 on success.
"""
import json
import os
import queue
import subprocess
import sys
import tempfile
import threading
import time

EXE = sys.argv[1]
PROGRAM = """#[expose(main)]
#[privileges(stdio.print)]

from std_io import print

def main() -> unit:
    let mut total = 0
    let mut i = 0
    while i < 3:
        total = total + i
        i = i + 1
    print(total)
"""
BP_LINE = 10  # total = total + i (envelope line added above)


def main():
    tmp = tempfile.mkdtemp(prefix="pia-dap-test-")
    prog = os.path.join(tmp, "prog.pia")
    with open(prog, "w") as fh:
        fh.write(PROGRAM)
    p = subprocess.Popen([EXE, "debug"], stdin=subprocess.PIPE,
                         stdout=subprocess.PIPE)
    responses = queue.Queue()

    def send(obj):
        body = json.dumps(obj).encode()
        p.stdin.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        p.stdin.flush()

    def reader():
        buf = p.stdout
        while True:
            headers = {}
            line = buf.readline()
            if not line:
                return
            while line.strip():
                if b":" in line:
                    k, v = line.decode().split(":", 1)
                    headers[k.strip()] = v.strip()
                line = buf.readline()
                if not line:
                    return
            n = int(headers.get("Content-Length", "0"))
            responses.put(json.loads(buf.read(n)))

    threading.Thread(target=reader, daemon=True).start()
    seq = [0]

    def req(command, arguments=None):
        seq[0] += 1
        send({"seq": seq[0], "type": "request", "command": command,
              "arguments": arguments or {}})
        return seq[0]

    def wait_for(pred, timeout=60):
        end = time.time() + timeout
        seen = []
        while time.time() < end:
            try:
                msg = responses.get(timeout=max(0.1, end - time.time()))
            except queue.Empty:
                break
            seen.append(msg)
            if pred(msg):
                return msg
        raise AssertionError("timeout waiting for message; saw %r" %
                             ([(m.get("command"), m.get("event")) for m in seen],))

    req("initialize", {"adapterID": "test"})
    wait_for(lambda m: m.get("command") == "initialize")
    req("launch", {"program": prog})
    wait_for(lambda m: m.get("command") == "launch")
    req("setBreakpoints", {"source": {"path": prog},
                           "breakpoints": [{"line": BP_LINE}]})
    msg = wait_for(lambda m: m.get("command") == "setBreakpoints")
    bps = msg["body"]["breakpoints"]
    assert bps and bps[0]["verified"] is True and bps[0]["line"] == BP_LINE, bps
    req("configurationDone")
    wait_for(lambda m: m.get("command") == "configurationDone")

    saw_output = False
    stack_checked = False
    terminated = False
    deadline = time.time() + 120
    while time.time() < deadline and not terminated:
        msg = responses.get(timeout=60)
        if msg.get("event") == "stopped":
            if not stack_checked:
                req("stackTrace", {"threadId": 1})
                st = wait_for(lambda m: m.get("command") == "stackTrace")
                frames = st["body"]["stackFrames"]
                assert frames and frames[0]["line"] == BP_LINE, frames
                assert frames[0]["source"]["path"] == prog, frames
                stack_checked = True
            req("continue", {"threadId": 1})
            wait_for(lambda m: m.get("command") == "continue")
        elif msg.get("event") == "output":
            if "3" in msg["body"].get("output", ""):
                saw_output = True
        elif msg.get("event") == "terminated":
            terminated = True
    # Drain briefly: the stdout reader thread may deliver the
    # output event just after the socket EOF terminated event.
    drain_deadline = time.time() + 10
    while not saw_output and time.time() < drain_deadline:
        try:
            msg = responses.get(timeout=2)
        except queue.Empty:
            break
        if msg.get("event") == "output" and "3" in msg["body"].get("output", ""):
            saw_output = True
    assert stack_checked, "never stopped at breakpoint"
    assert saw_output, "program output 3 not observed"
    assert terminated, "no terminated event"
    req("disconnect")
    rc = p.wait(timeout=15)
    assert rc == 0, rc
    print("DAP_TEST_OK")


if __name__ == "__main__":
    main()
