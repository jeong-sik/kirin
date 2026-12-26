"""Puts one bug at a time into the library, builds the tests, and says which of them notice it.
Usage: try_bugs.py [FIRST LAST]"""
import os, re, subprocess, sys, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import bugs

MCP = ['test_mcp', 'test_mcp_requests', 'test_mcp_http', 'test_mcp_stdio']
TESTS = {'lib/http/connection.ml': ['http/test_http']}
ENV = dict(os.environ, ALCOTEST_COLOR='never', NO_COLOR='1')

def build(tests):
    targets = [f'./test/{test}.exe' for test in tests]
    done = subprocess.run(['opam', 'exec', '--', 'dune', 'build', '--profile', 'release'] + targets,
                          capture_output=True, text=True, env=ENV)
    return done.returncode == 0, done.stdout + done.stderr

def noticed_by(tests):
    found = []
    for test in tests:
        try:
            done = subprocess.run([f'./{test}.exe'], cwd='_build/default/test', capture_output=True, text=True,
                                  env=ENV, timeout=100, errors='replace')
        except subprocess.TimeoutExpired:
            found.append(f'{test}: it does not end')
            continue
        failed = re.findall(r'^\s*\[FAIL\]\s+(.+?)\s{2,}\d+\s+(.+?)\.?\s*$', done.stdout + done.stderr, re.M)
        found += [f'{test}: {name}' for _, name in dict.fromkeys(failed)]
        if done.returncode != 0 and not failed:
            found.append(f'{test}: exit code {done.returncode}')
    return found

def steady():
    """The tests of the MCP server again and again: alone, and eight at the same time on fewer cores."""
    from concurrent.futures import ThreadPoolExecutor
    for width, times in ((1, 60), (8, 160)):
        for test in ('test_mcp_http', 'test_mcp_requests'):
            start = time.time()
            with ThreadPoolExecutor(width) as pool:
                found = [one for some in pool.map(lambda _: noticed_by([test]), range(times)) for one in some]
            print(f'{test}, {times} times, {width} at once on {os.cpu_count()} cores: {len(found)} failures {found[:5]}'
                  f' ({time.time() - start:.1f} s)', flush=True)

def main():
    first, last = (int(sys.argv[1]), int(sys.argv[2])) if len(sys.argv) > 2 else (0, len(bugs.ALL))
    everything = MCP + ['http/test_http']
    fine, output = build(everything)
    if not fine:
        print(output[-6000:]); sys.exit('the code without a bug does not build')
    before = noticed_by(everything)
    if before:
        print('\n'.join(before)); sys.exit('the tests fail without a bug')
    print('without a bug all tests pass', flush=True)
    steady()
    missed, broken = [], []
    for number, (name, path, old, new) in list(enumerate(bugs.ALL))[first:last]:
        start = time.time()
        text = open(path).read()
        if text.count(old) != 1:
            broken.append(name); print(f'{number}. {name}: the code is not there', flush=True); continue
        tests = TESTS.get(path, MCP)
        open(path, 'w').write(text.replace(old, new))
        try:
            fine, output = build(tests)
            if not fine:
                broken.append(name)
                errors = [line for line in output.split('\n') if line.strip()]
                print(f'{number}. {name}: DOES NOT BUILD', *errors[:14], sep='\n    ', flush=True)
                continue
            found = noticed_by(tests)
        finally:
            open(path, 'w').write(text)
        if not found: missed.append(name)
        print(f'{number}. {name}: ' + ('; '.join(found) if found else 'NOBODY NOTICES') + f' ({time.time() - start:.0f} s)', flush=True)
    print(f'{last - first} bugs, {len(missed)} that nobody notices, {len(broken)} that say nothing')
    for name in missed: print('  nobody notices:', name)
    for name in broken: print('  says nothing:', name)

main()
