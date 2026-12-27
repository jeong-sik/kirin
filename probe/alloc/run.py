"""run.py BEFORE_EXE AFTER_EXE: what a request costs before and after a change, one after the other on the same machine."""
import collections, os, re, signal, subprocess, sys, time, urllib.request

HZ = os.sysconf("SC_CLK_TCK")
EXES = {"before": sys.argv[1], "after": sys.argv[2]}
port = 8400


def cpu(pid):
    fields = open(f"/proc/{pid}/stat").read().rsplit(")", 1)[1].split()
    return (int(fields[11]) + int(fields[12])) / HZ


def get(path):
    return urllib.request.urlopen(f"http://127.0.0.1:{port}{path}").read().decode()


def wrk(path, connections, seconds):
    out = subprocess.run(["wrk", "-t1" if connections == 1 else "-t2", f"-c{connections}", f"-d{seconds}s", "--latency", f"http://127.0.0.1:{port}{path}"],
                         capture_output=True, text=True, check=True).stdout
    p50, p99 = (re.search(rf"{p}%\s+(\S+)", out).group(1) for p in (50, 99))
    return int(re.search(r"(\d+) requests in", out).group(1)), p50, p99


class Server:
    def __init__(self, exe, *words, backend="io-uring"):
        global port
        port += 1
        self.log = open("/tmp/log", "w")
        self.process = subprocess.Popen([EXES[exe], str(port), *words], env={**os.environ, "EIO_BACKEND": backend},
                                        stdout=self.log, stderr=self.log)

    def __enter__(self):
        for _ in range(100):
            try:
                get("/plain"); break
            except OSError:
                time.sleep(0.1)
        return self

    def __exit__(self, *_):
        self.process.send_signal(signal.SIGKILL)
        self.process.wait()
        self.log.close()


def row(title, words, path, connections, backend="io-uring"):
    for exe in EXES:
        with Server(exe, *words, backend=backend) as server:
            wrk(path, connections, 1)
            before, spent = [int(x) for x in get("/stats").split()], cpu(server.process.pid)
            total, p50, p99 = wrk(path, connections, 3)
            spent = cpu(server.process.pid) - spent
            after = [int(x) for x in get("/stats").split()]
            memory = re.search(r"VmHWM:\s+(\d+)", open(f"/proc/{server.process.pid}/status").read()).group(1)
            minor, promoted, major, minors, majors = [b - a for a, b in zip(before[:5], after[:5])]
            print(f"ROW {title:14} {path:7} {connections:4} clients {exe:6} | {total/3:7.0f}/s {spent/total*1e6:6.1f} us CPU p50 {p50:>8} p99 {p99:>8} | "
                  f"minor {minor/total:6.0f} words, promoted {promoted/total:5.0f}, major {major/total:5.0f} | "
                  f"{minors/3:5.0f} minor GCs/s, {majors/3:5.0f} major GCs/s, most memory {int(memory)/1024:.0f} MB", flush=True)


for turn in (1, 2, 3):
    row("one domain", (), "/plain", 64)
    for connections in (1, 64, 256):
        row("one domain", (), "/text", connections)
    row("poll", (), "/text", 64, backend="posix")
