"""check.py DOCUMENT… : compiles each example of the documents alone, and prints the first mistake of each."""
import concurrent.futures, os, pathlib, re, subprocess, sys

root = pathlib.Path.cwd()
work = root / "_examples"
work.mkdir(exist_ok=True)
tool = work / "examples_of"
subprocess.run(["ocamlfind", "ocamlopt", "-package", "compiler-libs.common", "-linkpkg",
                "-o", str(tool), str(root / "test/docs/examples_of.ml")], check=True)

env = dict(os.environ)
env["OCAMLPATH"] = str(root / "_build/install/default/lib") + ":" + env.get("OCAMLPATH", "")
packages = ("kirin kirin.http kirin.auth kirin.htmx kirin.mcp kirin.trpc kirin.react kirin-tls kirin-client "
            "kirin-oauth kirin-db kirin-postgresql kirin-graphql kirin-grpc kirin-webrtc kirin-browser kirin-testing "
            "eio_main eio.unix js_of_ocaml").split()
query = subprocess.run(["ocamlfind", "query", "-r", "-i-format", *packages], env=env, capture_output=True, text=True)
if query.returncode:
    sys.exit(query.stderr)
includes = query.stdout.split()


def compile_one(path):
    r = subprocess.run(["ocamlc", "-w", "-a", "-c", *includes, str(path)], cwd=root, capture_output=True, text=True)
    return path, r.returncode, r.stderr


ansi = re.compile(r"\x1b\[[0-9;]*m")
for name in sys.argv[1:]:
    flags = ["--first-section"] if name.startswith("BREAKING") else []
    folder = work / pathlib.Path(name).stem.replace("-", "_").lower()
    folder.mkdir(exist_ok=True)
    text = subprocess.run([str(tool), name, name, *flags], check=True, capture_output=True, text=True).stdout
    first, *parts = re.split(r"(?m)^(?=module _ (?:\(Hole : Anything\)|= struct open! Kirin ))", text)
    files = []
    for i, part in enumerate(parts):
        path = folder / f"example_{i:03}.ml"
        path.write_text(first + part)
        files.append(path)
    wrong = 0
    with concurrent.futures.ThreadPoolExecutor(4) as pool:
        for path, code, err in pool.map(compile_one, files):
            if code:
                wrong += 1
                err = ansi.sub("", err)
                place = re.findall(r'File "([^"]+)", lines? ([\d-]+)', err)
                error = err[err.find("Error:"):] if "Error:" in err else err
                error = " ".join(error.split())[:700]
                print(f"BAD {':'.join(place[0]) if place else path.name} {error}", flush=True)
    print(f"SUM {name}: {wrong} of {len(files)} do not compile", flush=True)
