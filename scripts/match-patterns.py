#!/usr/bin/env python3
"""Say whether texts match regular expressions, for the tests of Warpy.Pattern.

    scripts/match-patterns.py < CASES.json

Reads a JSON array of [pattern, text] pairs, as Warpy.Pattern.patternText
writes the patterns: anchored with ^ and $. Writes a JSON array of booleans,
one for each pair: whether Python's re module matches the whole text.

Python's $ also matches before a final newline, where ECMA-262's does not,
so the anchors are taken off and re.fullmatch decides instead.
"""

import json
import re
import sys


def whole(pattern, text):
    if not (pattern.startswith("^") and pattern.endswith("$")):
        raise ValueError("not anchored: " + pattern)
    return re.fullmatch(pattern[1:-1], text) is not None


def main():
    cases = json.load(sys.stdin)
    json.dump([whole(p, t) for p, t in cases], sys.stdout)
    return 0


if __name__ == "__main__":
    sys.exit(main())
