"""check.py : compiles each example of the documents alone, and prints the first mistake of each."""
import collections, concurrent.futures, os, pathlib, re, subprocess, sys

here = pathlib.Path(__file__).parent
root = pathlib.Path.cwd()
work = root / "_examples"
work.mkdir(exist_ok=True)
tool = work / "examples_of"
subprocess.run(["ocamlfind", "ocamlopt", "-package", "compiler-libs.common", "-linkpkg",
                "-o", str(tool), str(here / "examples_of.ml")], check=True)

env = dict(os.environ)
env["OCAMLPATH"] = str(root / "_build/install/default/lib") + ":" + env.get("OCAMLPATH", "")
packages = ("kirin kirin.http kirin.auth kirin.htmx kirin.mcp kirin.trpc kirin.react kirin-tls kirin-client "
            "kirin-oauth kirin-db kirin-postgresql kirin-graphql kirin-grpc kirin-webrtc kirin-browser "
            "eio_main eio.unix js_of_ocaml").split()
query = subprocess.run(["ocamlfind", "query", "-r", "-i-format", *packages], env=env, capture_output=True, text=True)
if query.returncode:
    sys.exit(query.stderr)
includes = query.stdout.split()
print(len(includes) // 1, "words of include flags")

def compile_one(path):
    r = subprocess.run(["ocamlc", "-w", "-a", "-c", *includes, str(path)], cwd=root, capture_output=True, text=True)
    return path, r.returncode, r.stderr

ansi = re.compile(r"\x1b\[[0-9;]*m")
for name in sys.argv[1:]:
    folder = work / pathlib.Path(name).stem.replace("-", "_").lower()
    folder.mkdir(exist_ok=True)
    subprocess.run([str(tool), name, "--into", str(folder)], check=True)
    files = sorted(folder.glob("*.ml"))
    wrong = 0
    with concurrent.futures.ThreadPoolExecutor(4) as pool:
        for path, code, text in pool.map(compile_one, files):
            if code:
                wrong += 1
                text = ansi.sub("", text)
                place = re.findall(r'File "[^"]+", lines? ([\d-]+)', text)
                error = text[text.find("Error:"):] if "Error:" in text else text
                error = " ".join(error.split())[:420]
                print(f"BAD {name}:{place[0] if place else '?'} (block {path.stem[5:].lstrip('0')}) {error}")
    print(f"SUM {name}: {wrong} of {len(files)} do not compile")
