"""run.py COST_EXE HELLO_GO: what a request costs, for each route of cost.ml and for two others."""
import os, re, signal, subprocess, sys, time, urllib.request

HZ = os.sysconf("SC_CLK_TCK")
SECONDS = 4


def cpu(pid):
    fields = open(f"/proc/{pid}/stat").read().rsplit(")", 1)[1].split()
    return (int(fields[11]) + int(fields[12])) / HZ


def load(pid, url, connections):
    before = cpu(pid)
    out = subprocess.run(["wrk", "-t1" if connections == 1 else "-t2", f"-c{connections}", f"-d{SECONDS}s", "--latency", url],
                         capture_output=True, text=True, check=True).stdout
    spent = cpu(pid) - before
    total = int(re.search(r"(\d+) requests in", out).group(1))
    p50, p99 = (re.search(rf"\b{p}%\s+(\S+)", out).group(1) for p in (50, 99))
    bad = re.search(r"(Socket errors.*|Non-2xx.*)", out)
    return total / SECONDS, spent / total * 1e6, p50, p99, bad.group(1) if bad else ""


def server(title, command, routes, port, env=None, rounds=2):
    process = subprocess.Popen(command + [str(port)] + (["logs"] if "log" in title else []), env={**os.environ, **(env or {})},
                               stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    try:
        for _ in range(100):
            try:
                urllib.request.urlopen(f"http://127.0.0.1:{port}{routes[0]}").read(); break
            except OSError:
                time.sleep(0.1)
        for round_ in range(rounds):
            for route in routes:
                url = f"http://127.0.0.1:{port}{route}"
                one, one_cpu, p50, p99, bad1 = load(process.pid, url, 1)
                many, many_cpu, m50, m99, bad2 = load(process.pid, url, 64)
                print(f"ROW {title:22} {route:18} | 1 client: {p50:>9} p50 {p99:>9} p99 {one_cpu:6.1f} us CPU "
                      f"| 64: {many:8.0f}/s {many_cpu:6.1f} us CPU {m50:>9} p50 {m99:>9} p99 {bad1} {bad2}", flush=True)
    finally:
        process.send_signal(signal.SIGKILL)
        process.wait()


cost, go = sys.argv[1:3]
kirin = ["/plain", "/param/ann", "/json", "/page", "/run", "/run10", "/seen", "/background", "/owner/plain", "/owner/seen", "/owner/background"]
server("kirin io_uring", [cost], kirin, 8101, {"EIO_BACKEND": "io-uring"})
server("kirin poll", [cost], ["/plain", "/run", "/owner/plain"], 8102, {"EIO_BACKEND": "posix"})
server("kirin io_uring + log", [cost], ["/plain"], 8103, {"EIO_BACKEND": "io-uring"})
server("Go, one thread", [go], ["/plain"], 8104)
server("Node", ["node", "probe/cost/hello.mjs"], ["/plain"], 8105)
