"""Puts one deliberate bug after the other into copies of this folder, and says which
test has noticed each.

usage: opam exec -- python3 .github/probe/run.py .github/probe/PART.json

PART.json: {"programs": {"lib/a.ml": [["test/first.exe"], ["test/if_it_survives.exe"]]},
            "also": {"test/first.exe": ["test/what_it_starts.exe"]},
            "bugs": [{"name", "edits": [{"file", "old", "new"}]}]}
"""
import collections, json, os, queue, re, resource, shutil, subprocess, sys, threading, time

root = os.getcwd()
spec = json.load(open(sys.argv[1]))
work = os.path.join(os.environ.get("RUNNER_TEMP", "/tmp"), "probe")
workers = int(os.environ.get("WORKERS", os.cpu_count()))
in_time = int(os.environ.get("SECONDS_PER_PROGRAM", 90))
results, lock = [], threading.Lock()

# A bug may leave something unused. In the dev profile dune compiles one module without
# looking into the others, so a change costs one module and one program.
no_warnings = "(env (_ (flags (:standard -w -a))))\n"


def say(outcome, name, by="", seconds=0.0):
    with lock:
        results.append((outcome, name, by))
        print(f"{outcome:12} {seconds:5.1f}s  {name}  <- {by}"[:400], flush=True)


def build(folder, programs, jobs):
    command = ["dune", "build", "--root", ".", "--profile", "dev", "-j", str(jobs)]
    others = [other for program in programs for other in spec["also"].get(program, [])]
    return subprocess.run([*command, *programs, *others], cwd=folder, capture_output=True, text=True)


def limit_memory():
    resource.setrlimit(resource.RLIMIT_AS, (8 << 30, 8 << 30))


def why(output):
    lines = [re.sub(r"\x1b\[[0-9;]*m", "", line).strip() for line in output.splitlines()]
    failed = [re.sub(r"\s+", " ", l.split("[FAIL]")[1]).strip() for l in lines if "[FAIL]" in l]
    return failed[0] if failed else "no test: " + " ".join(lines[-3:])[-200:]


def tested(folder, program):
    path = os.path.join(folder, "_build/default", program)
    log = tempfile_of(folder)
    # A program that is killed may leave others behind that keep a pipe open.
    with open(log, "w") as output:
        process = subprocess.Popen(
            [path, "test", "--color=never", "--bail", "--compact"], cwd=os.path.dirname(path),
            stdout=output, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL,
            start_new_session=True, preexec_fn=limit_memory)
        try:
            code = process.wait(timeout=in_time)
        except subprocess.TimeoutExpired:
            code = None
        finally:
            try:
                os.killpg(process.pid, 9)
            except ProcessLookupError:
                pass
            process.wait()
    text = open(log, errors="replace").read()
    name = os.path.basename(program)[: -len(".exe")]
    if code is None:
        return f"{name}: hangs"
    return None if code == 0 else f"{name}: {why(text)}"


def tempfile_of(folder):
    return folder + ".log"


def tried(folder, bug):
    texts = {}
    for edit in bug["edits"]:
        path = os.path.join(folder, edit["file"])
        text = texts.setdefault(path, open(path).read())
        now = open(path).read()
        if now.count(edit["old"]) != 1:
            for path, text in texts.items():
                open(path, "w").write(text)
            return "BAD", f"{now.count(edit['old'])} times in {edit['file']}"
        open(path, "w").write(now.replace(edit["old"], edit["new"]))
    try:
        for programs in spec["programs"][bug["edits"][0]["file"]]:
            built = build(folder, programs, 2)
            if built.returncode:
                error = " ".join(built.stderr.split())
                return "NO BUILD", error[error.find("Error:"):][:300]
            for program in programs:
                by = tested(folder, program)
                if by:
                    return "caught", by
        return "SURVIVED", ""
    finally:
        for path, text in texts.items():
            open(path, "w").write(text)


def work_in(folder, bugs):
    while True:
        try:
            bug = bugs.get_nowait()
        except queue.Empty:
            return
        start = time.monotonic()
        try:
            outcome, by = tried(folder, bug)
        except Exception as error:
            outcome, by = "BROKEN", repr(error)
        say(outcome, bug["name"], by, time.monotonic() - start)


def main():
    first = os.path.join(work, "w0")
    leave_out = shutil.ignore_patterns("_opam", "_build", ".git", "node_modules")
    shutil.copytree(root, first, symlinks=True, ignore=leave_out)
    assert not os.path.exists(os.path.join(first, "dune"))
    open(os.path.join(first, "dune"), "w").write(no_warnings)
    programs = sorted({p for levels in spec["programs"].values() for l in levels for p in l})
    built = build(first, programs, os.cpu_count())
    if built.returncode:
        sys.exit(built.stderr[-5000:])
    # Without any bug they have to pass.
    for program in programs:
        by = tested(first, program)
        if by:
            sys.exit(f"without a bug: {by}\n" + open(tempfile_of(first)).read()[-5000:])
    folders = [os.path.join(work, f"w{i}") for i in range(workers)]
    for folder in folders[1:]:
        subprocess.run(["cp", "-a", first, folder], check=True)
    bugs = queue.Queue()
    for bug in spec["bugs"]:
        bugs.put(bug)
    threads = [threading.Thread(target=work_in, args=(folder, bugs)) for folder in folders]
    for thread in threads:
        thread.start()
    for thread in threads:
        thread.join()
    counts = collections.Counter(outcome for outcome, _, _ in results)
    print("\n=== not caught ===")
    for outcome, name, by in sorted(results):
        if outcome != "caught":
            print(f"{outcome}\t{name}\t{by}")
    print("=== end ===", dict(counts), "of", len(spec["bugs"]))


main()
