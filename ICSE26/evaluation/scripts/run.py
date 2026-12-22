#!/usr/bin/env python3
"""Run Goblin in --multiple-solutions mode on a grammar for a fixed time.

Usage:
  run.py GRAMMAR SECONDS OUTPUT [GOBLIN_FLAG ...]

Saves Goblin's raw output to OUTPUT and the time (in seconds since the start) at
which each input began to appear to OUTPUT.ts. Flags after OUTPUT are passed to
Goblin unchanged; otherwise Goblin runs with its defaults. Runs the `goblin` found
on PATH, or the binary named by the GOBLIN environment variable.

Example:
  python3 ICSE26/evaluation/scripts/run.py ICSE26/evaluation/c.gbl 3600 c.out
  python3 ICSE26/evaluation/scripts/analyze.py ICSE26/evaluation/c.gbl c.out --serializer c --duration 3600
"""
import os
import subprocess
import sys
import time


def main():
    if len(sys.argv) < 4:
        sys.exit(__doc__)
    grammar, seconds, output = sys.argv[1:4]
    goblin = os.environ.get('GOBLIN', 'goblin')
    cmd = ['timeout', seconds, goblin, '--file', grammar, '--multiple-solutions'] + sys.argv[4:]
    start = time.time()
    with open(output, 'w') as out, open(output + '.ts', 'w') as ts:
        proc = subprocess.Popen(cmd, stdout=subprocess.PIPE, text=True)
        for line in proc.stdout:
            # Goblin prints a '$' line before each input
            if line.startswith('$'):
                ts.write('%.3f\n' % (time.time() - start))
            out.write(line)
        proc.wait()
    # 124 is timeout's exit status when the time limit was reached
    if proc.returncode not in (0, 124):
        sys.exit('goblin exited with status %d' % proc.returncode)


if __name__ == '__main__':
    main()
