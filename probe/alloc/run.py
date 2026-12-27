"""run.py ALLOC_EXE: what a request allocates, with several settings of the garbage collector, and where."""
import collections, os, re, signal, subprocess, sys, time, urllib.request

HZ = os.sysconf("SC_CLK_TCK")
EXE = sys.argv[1]
port = 8400


def cpu(pid):
    fields = open(f"/proc/{pid}/stat").read().rsplit(")", 1)[1].split()
    return (int(fields[11]) + int(fields[12])) / HZ


def get(path):
    return urllib.request.urlopen(f"http://127.0.0.1:{port}{path}").read().decode()


def wrk(path, connections, seconds):
    out = subprocess.run(["wrk", "-t1" if connections == 1 else "-t2", f"-c{connections}", f"-d{seconds}s", f"http://127.0.0.1:{port}{path}"],
                         capture_output=True, text=True, check=True).stdout
    return int(re.search(r"(\d+) requests in", out).group(1))


class Server:
    def __init__(self, *words, params=""):
        global port
        port += 1
        self.process = subprocess.Popen([EXE, str(port), *words], env={**os.environ, "EIO_BACKEND": "io-uring", "OCAMLRUNPARAM": params},
                                        stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)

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


def row(title, words, params, path, connections):
    with Server(*words, params=params) as server:
        wrk(path, connections, 1)
        before, spent = [int(x) for x in get("/stats").split()], cpu(server.process.pid)
        total = wrk(path, connections, 3)
        spent = cpu(server.process.pid) - spent
        after = [int(x) for x in get("/stats").split()]
        minor, promoted, major, minors, majors = [b - a for a, b in zip(before[:5], after[:5])]
        print(f"ROW {title:24} {params:10} {path:7} {connections:4} clients | {total/3:7.0f}/s {spent/total*1e6:6.1f} us CPU | "
              f"minor {minor/total:7.0f} words, promoted {promoted/total:6.0f}, major {major/total:6.0f} | "
              f"{minors/3:6.0f} minor GCs/s, {majors/3:6.1f} major GCs/s, heap {after[5]*8/1e6:.1f} MB", flush=True)


for params in ("", "s=1M", "s=4M", "s=1M,o=200", "o=200"):
    row("one domain", (), params, "/plain", 64)
row("one domain", (), "", "/plain", 1)
row("one domain", (), "", "/plain", 256)
row("one domain", (), "s=1M", "/plain", 256)
row("with an owner", ("owner",), "", "/plain", 64)
row("with an owner", ("owner",), "s=1M", "/plain", 64)
row("with the log", ("logs",), "", "/plain", 64)
row("with the log", ("logs",), "s=1M", "/plain", 64)
row("one domain", (), "", "/json", 64)
row("one domain", (), "", "/page", 64)


def where(title, words, path, connections):
    with Server(*words, "sample") as server:
        get("/stats")
        total = wrk(path, connections, 3)
        lines = [line.split("\t") for line in get("/words").splitlines()]
    print(f"ROW ====== {title}: {total} requests")
    for kind in ("minor", "major"):
        samples = [(int(size), float(count) / total, stack.split("|")) for k, size, count, stack in lines if k == kind]
        print(f"ROW -- {kind}: {sum(count for _, count, _ in samples):.0f} words for each request")
        places, functions, direct = collections.Counter(), collections.Counter(), collections.Counter()
        for size, count, stack in samples:
            ours = [frame for frame in stack if "@lib/" in frame and "eio" not in frame.split("@")[1].split("/")[1]]
            direct[stack[0] + (f" [{size} words]" if kind == "major" else "")] += count
            places[(ours[0] if ours else "- " + stack[min(len(stack) - 1, 3)])] += count
            for name in {frame.split("@")[0] for frame in stack}:
                functions[name] += count
        for name, table, most in (("in", direct, 45), ("of", places, 70), ("incl", functions, 70)):
            for key, count in table.most_common(most):
                if count >= 4:
                    print(f"ROW {kind} {name:4} {count:7.1f}  {key}")


where("plain", (), "/plain", 64)
where("plain with the log", ("logs",), "/plain", 64)
