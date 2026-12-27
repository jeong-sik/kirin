"""check.py FILE… : compiles each example of the documents and interfaces alone, and prints the first mistake of each."""
import concurrent.futures, os, pathlib, re, subprocess, sys

root = pathlib.Path.cwd()
work = root / "_examples"
work.mkdir(exist_ok=True)
tool = work / "examples_of"
subprocess.run(["ocamlfind", "ocamlopt", "-package", "compiler-libs.common,str", "-linkpkg",
                "-o", str(tool), str(root / "test/docs/examples_of.ml")], check=True)

env = dict(os.environ)
env["OCAMLPATH"] = str(root / "_build/install/default/lib") + ":" + env.get("OCAMLPATH", "")
packages = ("kirin kirin.http kirin.auth kirin.htmx kirin.mcp kirin.trpc kirin.react kirin.angular kirin.solid "
            "kirin.tanstack kirin-tls kirin-client "
            "kirin-oauth kirin-db kirin-postgresql kirin-graphql kirin-grpc kirin-webrtc kirin-browser kirin-testing "
            "eio_main eio.unix js_of_ocaml").split()
query = subprocess.run(["ocamlfind", "query", "-r", "-i-format", *packages], env=env, capture_output=True, text=True)
if query.returncode:
    sys.exit(query.stderr)
includes = query.stdout.split()


def compile_one(path):
    # The flags of dune's dev profile.
    r = subprocess.run(["ocamlc", "-w", "-a", "-strict-sequence", "-strict-formats", "-c", *includes, str(path)], cwd=root, capture_output=True, text=True)
    return path, r.returncode, r.stderr


ansi = re.compile(r"\x1b\[[0-9;]*m")


def check(title, files, flags=()):
    folder = work / re.sub(r"\W", "_", title).lower()
    folder.mkdir(exist_ok=True)
    text = subprocess.run([str(tool), *flags, *files], check=True, capture_output=True, text=True).stdout
    first, *parts = re.split(r"(?m)^(?=module _ (?:\(Hole : Anything\)|= struct open! Kirin ))", text)
    paths = []
    for i, part in enumerate(parts):
        path = folder / f"example_{i:03}.ml"
        path.write_text(first + part)
        paths.append(path)
    wrong = 0
    with concurrent.futures.ThreadPoolExecutor(4) as pool:
        for path, code, err in pool.map(compile_one, paths):
            if code:
                wrong += 1
                err = ansi.sub("", err)
                place = re.findall(r'File "([^"]+)", lines? ([\d-]+)', err)
                error = err[err.find("Error:"):] if "Error:" in err else err
                error = " ".join(error.split())[:700]
                print(f"BAD {':'.join(place[0]) if place else path.name} {error}", flush=True)
    print(f"SUM {title}: {wrong} of {len(paths)} do not compile", flush=True)


documents = [f for f in sys.argv[1:] if f.endswith(".md")]
interfaces = [f for f in sys.argv[1:] if f.endswith(".mli")]
for name in documents:
    check(name, [name], ["--first-section"] if name.startswith("BREAKING") else [])
if interfaces:
    check("interfaces", interfaces)
