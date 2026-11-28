"""Optional POSIX pseudo-terminal integration test: python3 test/tui.test.py.

Requires pyte (a terminal emulator), no changes to real repositories or keys.
"""
import codecs
import fcntl
import json
import os
from pathlib import Path
import pty
import select
import struct
import subprocess
import tempfile
import termios
import time

import pyte


binary = os.environ.get("GREMLIN_BINARY") or subprocess.check_output(
    ["cabal", "list-bin", "exe:gremlin"], text=True).strip()


with tempfile.TemporaryDirectory(prefix="gremlin-tui-test-") as fixture:
    repo = Path(fixture) / "repo"
    repo.mkdir()
    home = Path(fixture) / "home"
    home.mkdir()
    env = {**os.environ, "HOME": str(home), "TERM": "xterm-256color"}
    for variable in ["GREMLIN_IDENTITY", "GREMLIN_REPO", "GREMLIN_SERVE_DAEMON", "GREMLIN_AGENT_ID"]:
        env.pop(variable, None)

    def cli(*args):
        return subprocess.check_output([binary, "--repo", str(repo), "--json", *args], env=env, text=True)

    subprocess.run(["git", "-C", str(repo), "init", "-q"], check=True)
    cli("init")
    body = """# A focused repair

Make the **chunk mesher** render adjacent blocks correctly.
The next line remains separate.

- [x] Reproduce the seam
- [ ] Repair the mesher

| Input | Expected |
| --- | --- |
| `a | b` | no seam |

```haskell
mesh chunk = faces chunk
```

[Source](src/Mesh.hs:14)
"""
    issue = json.loads(cli("issue", "add", "--title", "Repair chunk mesher", "--body", body, "--tag", "bug"))["id"]
    cli("issue", "add", "--title", "Clarify controls", "--body", "Document movement.", "--tag", "docs")
    closed = json.loads(cli("issue", "add", "--title", "Closed inventory bug", "--body", "Already repaired."))["id"]
    cli("issue", "resolve", closed)
    cli("issue", "comment", issue, "--message", "A reviewer confirmed the seam.")
    redirected = subprocess.run([binary, "--repo", str(repo), "tui"], env=env, text=True, capture_output=True)
    assert redirected.returncode == 6 and "interactive terminal" in redirected.stderr, redirected

    master, slave = pty.openpty()
    original = termios.tcgetattr(slave)
    fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 32, 120, 0, 0))
    screen = pyte.Screen(120, 32)
    stream = pyte.Stream(screen)
    decoder = codecs.getincrementaldecoder("utf-8")("replace")
    raw = bytearray()
    process = subprocess.Popen([binary, "--repo", str(repo), "tui"], env=env,
                               stdin=slave, stdout=slave, stderr=slave, start_new_session=True)

    def view():
        return "\n".join(screen.display)

    def wait(predicate, timeout=15):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            readable, _, _ = select.select([master], [], [], 0.1)
            if readable:
                chunk = os.read(master, 65536)
                raw.extend(chunk)
                stream.feed(decoder.decode(chunk))
            if predicate(view()):
                return view()
            if process.poll() is not None:
                raise AssertionError(f"TUI exited early ({process.returncode}):\n{view()}")
        raise AssertionError("Timed out waiting for screen:\n" + view())

    def send(value):
        os.write(master, value.encode())

    try:
        wait(lambda text: "2/2 issues" in text and "GREMLIN" in text)
        send("/mesher")
        wait(lambda text: "1/1 issues" in text and "Repair chunk mesher" in text)
        send("\r")
        wait(lambda text: "chunk mesher" in text and "A focused repair" in text)
        assert "Closed inventory bug" not in view()
        send("\r")  # full reader
        wait(lambda text: "mesh chunk = faces chunk" in text)
        send("\x1b[F")  # reader End
        wait(lambda text: "A reviewer confirmed the seam." in text)
        send("\x1b")
        wait(lambda text: "Issues" in text and "1/1 issues" in text)
        send("tbug AND")
        wait(lambda text: "expected" in text.lower())
        send("\x7f\x7f\x7f\x7f")
        wait(lambda text: "1/1 issues" in text and "expected" not in text.lower())
        send("\r")
        # Live refresh should keep both the active search and selected issue.
        cli("issue", "add", "--title", "Another mesher bug", "--body", "One new finding.", "--tag", "bug")
        wait(lambda text: "2/2 issues" in text and "Another mesher bug" in text)
        assert "mesher" in view()
        # Narrow terminals switch between list and full-width reader.
        screen.resize(lines=22, columns=60)
        fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 22, 60, 0, 0))
        process.send_signal(__import__("signal").SIGWINCH)
        wait(lambda text: "GREMLIN" in text and "Issues" in text)
        send("\t")
        send("\x1b[H")
        wait(lambda text: "Read" in text and "chunk mesher" in text)
        send("?")
        wait(lambda text: "Read-only" in text)
        send("\x1b")
        wait(lambda text: "Read-only" not in text and "Read" in text)
        snapshot = os.environ.get("GREMLIN_TUI_SNAPSHOT")
        if snapshot:
            # Test-only optional artifact, never repository data.
            Path(snapshot).write_text(view())
        before = subprocess.check_output(["git", "-C", str(repo), "for-each-ref", "refs/gremlin/"], text=True)
        send("q")
        wait(lambda _: process.poll() is not None, timeout=10)
        assert process.returncode == 0, process.returncode
        restored = termios.tcgetattr(slave)
        # macOS may set PENDIN when cooked input is re-enabled. It is a
        # transient kernel "reprint queued input" marker, not an input mode.
        original[3] &= ~getattr(termios, "PENDIN", 0)
        restored[3] &= ~getattr(termios, "PENDIN", 0)
        assert restored == original, f"terminal input flags were not restored: {original!r} -> {restored!r}"
        after = subprocess.check_output(["git", "-C", str(repo), "for-each-ref", "refs/gremlin/"], text=True)
        assert before == after, "browsing changed canonical refs"
        print("PASS: search, Markdown, comments, tag errors, local refresh, resize, help, read-only refs, terminal restoration")
    finally:
        if process.poll() is None:
            process.kill()
            process.wait(timeout=10)
        os.close(master)
        os.close(slave)
