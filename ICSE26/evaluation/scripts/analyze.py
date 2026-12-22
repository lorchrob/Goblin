#!/usr/bin/env python3
"""Compute input-generation metrics from a Goblin --multiple-solutions output file.

Usage:
  analyze.py GRAMMAR OUTPUT [--serializer c|csv|xml|generic] [--duration SECONDS]
             [-k K] [--missing] [--json]

Reports:
  - number of inputs, and inputs/min if --duration (the length of the run) is given;
  - k-path coverage (default k = 3): the share of the grammar's k-paths (chains of k
    nested symbols, ignoring symbols whose names start with '_') seen in some input;
  - mean serialized length, using the serializer of the given case study (generic
    concatenates leaf values in order);
  - number of distinct tree shapes (trees with leaf values ignored);
  - time to the first input, if OUTPUT.ts (written by run.py) exists.

Also accepts output from older Goblin versions, whose labels carry a numeric suffix
(e.g. statement0) instead of an @-annotation.
"""
import argparse
import json
import os
import re
import sys

sys.setrecursionlimit(100000)


def strip_constraints(text):
    """Grammar text without comments and {...} constraint blocks."""
    out, depth, in_string, i = [], 0, False, 0
    while i < len(text):
        c = text[i]
        i += 1
        if c == '"':
            in_string = not in_string
        if not in_string and text.startswith('//', i - 1):
            while i < len(text) and text[i] != '\n':
                i += 1
            continue
        if not in_string and c == '{':
            depth += 1
            continue
        if not in_string and c == '}':
            depth -= 1
            continue
        if depth == 0:
            out.append(c)
    return ''.join(out)


class Grammar:
    """Production rules (each a list of alternatives, each a list of symbols), the start
    symbol, and every symbol named anywhere in the grammar."""

    def __init__(self, path):
        raw = open(path).read()
        self.rules, self.start = {}, None
        for stmt in strip_constraints(raw).split(';'):
            if '::=' in stmt:
                lhs, rhs = stmt.split('::=', 1)
                lhs = re.findall(r'<([^>]+)>', lhs)[0]
                self.rules[lhs] = [re.findall(r'<([^>]+)>', alt) for alt in rhs.split('|')]
                self.start = self.start or lhs
        self.symbols = set(self.rules) | set(re.findall(r'<([^>]+)>', raw))

    def reachable(self):
        seen, todo = set(), [self.start]
        while todo:
            s = todo.pop()
            if s not in seen:
                seen.add(s)
                todo.extend(c for alt in self.rules.get(s, ()) for c in alt)
        return seen

    def kpaths(self, k):
        """k-paths over non-underscore symbols reachable from the start symbol."""
        reachable = self.reachable()
        children = {s: {c for alt in self.rules.get(s, ()) for c in alt if not c.startswith('_')}
                    for s in reachable if not s.startswith('_')}
        return kpaths_of(children, k)

    def old_style_alternative(self, sym, kid_labels):
        """Alternative of an old-format node, whose children are numbered by occurrence
        within the rule (e.g. the third <paren_expr> in the rule's alternatives is paren_expr2)."""
        counts = {}
        for i, alt in enumerate(self.rules.get(sym, ())):
            labels = []
            for c in alt:
                labels.append(c + str(counts.get(c, 0)))
                counts[c] = counts.get(c, 0) + 1
            if labels == kid_labels:
                return i
        return None


def kpaths_of(children, k):
    paths = set()

    def go(sym, path):
        path = path + [sym]
        if len(path) == k:
            paths.add('/'.join(path))
            return
        for c in children.get(sym, ()):
            go(c, path)

    for s in children:
        go(s, [])
    return paths


def tokenize(s):
    return re.findall(r'\(|\)|"(?:[^"]|"")*"|[^\s()"]+', s)


def parse_sexp(tokens):
    stack = [[]]
    for t in tokens:
        if t == '(':
            stack.append([])
        elif t == ')':
            x = stack.pop()
            stack[-1].append(x)
        else:
            stack[-1].append(t)
    return stack[0][0]


class Node:
    """A grammar term; alt is the index of the alternative that derived it, if known."""
    __slots__ = ('label', 'kids', 'value', 'alt')

    def __init__(self, label, kids, value, alt):
        self.label, self.kids, self.value, self.alt = label, kids, value, alt


def symbol_of(label, symbols):
    """Grammar symbol of an output label, or None if the label is not a symbol."""
    label = label.split('@')[0]
    # Older Goblin versions append a numeric suffix to every label
    while label not in symbols and label[-1:].isdigit():
        label = label[:-1]
    return label if label in symbols else None


def to_tree(sx, grammar):
    """A list whose head is a grammar symbol is a node; anything else is a leaf value."""
    symbols = grammar.symbols
    lab = symbol_of(sx[0], symbols) if isinstance(sx, list) and sx and isinstance(sx[0], str) else None
    if lab is None:
        raise ValueError('not a node: %r' % (sx,))
    kids, kid_labels, vals = [], [], []
    for c in sx[1:]:
        if isinstance(c, list) and c and isinstance(c[0], str) and symbol_of(c[0], symbols):
            kids.append(to_tree(c, grammar))
            kid_labels.append(c[0])
        else:
            vals.append(c)
    # A child's label carries @{i}, the alternative of its parent that produced it
    marks = [m for m in (re.match(r'[^@]*@\{(\d+)\}', l) for l in kid_labels) if m]
    if marks:
        alt = int(marks[0].group(1))
    elif kid_labels and not any('@' in l for l in kid_labels):
        alt = grammar.old_style_alternative(lab, kid_labels)
    else:
        alt = None
    return Node(lab, kids, vals[0] if vals else None, alt)


def decode_string(s):
    """Characters of a Goblin string literal: "" is a quote, \\u{h} the byte with hex value h."""
    s = s.replace('""', '"')
    return re.sub(r'\\u\{([0-9a-fA-F]+)\}', lambda m: chr(int(m.group(1), 16)), s)


def val_str(v):
    if isinstance(v, str):
        if v.startswith('"'):
            return decode_string(v[1:-1])
        return v
    if isinstance(v, list) and len(v) == 2 and v[0] == '-':
        return '-' + val_str(v[1])
    if isinstance(v, list):
        return ' '.join(val_str(x) for x in v)
    return str(v)


def kids_nu(n):
    return [c for c in n.kids if not c.label.startswith('_')]


# Serializers of the paper's case studies (ICSE26/evaluation/c.gbl, csv.gbl, xml.gbl)
def ser_c(n):
    L, k = n.label, kids_nu(n)
    if L == 'statement':
        return ser_c(k[0])
    # The if-then and while alternatives have the same children, so go by alternative
    if L == 'rec-statement':
        if n.alt == 0:
            return '{\n' + ser_c(k[0]) + '}'
        if n.alt == 1:
            return 'if (' + ser_c(k[0]) + ') ' + ser_c(k[1]) + ' else ' + ser_c(k[2])
        if n.alt == 2:
            return 'if ' + ser_c(k[0]) + ' ' + ser_c(k[1])
        if n.alt == 3:
            return 'while ' + ser_c(k[0]) + ' ' + ser_c(k[1])
        if n.alt == 4:
            return 'do { ' + ser_c(k[0]) + ' } while (' + ser_c(k[1]) + ');'
        if n.alt == 5:
            return ser_c(k[0]) + ';'
    if L == 'block-statements':
        return ser_c(k[0]) + '\n' + ser_c(k[1]) if len(k) == 2 else ''
    if L == 'block-statement':
        return ser_c(k[0])
    if L == 'declaration':
        if len(k) == 2:
            return 'int ' + val_str(k[0].value) + ' = ' + ser_c(k[1]) + ';'
        return 'int ' + val_str(k[0].value) + ';'
    if L == 'paren_expr':
        return '(' + ser_c(k[0]) + ')'
    if L == 'expr':
        return val_str(k[0].value) + ' = ' + ser_c(k[1]) if len(k) == 2 else ser_c(k[0])
    if L == 'test':
        return ser_c(k[0]) + ' < ' + ser_c(k[1]) if len(k) == 2 else ser_c(k[0])
    if L == 'sum':
        return ser_c(k[0]) + ' + ' + ser_c(k[1]) if len(k) == 2 else ser_c(k[0])
    if L == 'term':
        return ser_c(k[0]) if k[0].label == 'paren_expr' else val_str(k[0].value)
    raise ValueError(L)


def ser_csv(n):
    L, k = n.label, kids_nu(n)
    if L == 'csv-file':
        header = [c for c in k if c.label == 'csv-header'][0]
        records = [c for c in k if c.label == 'csv-records'][0]
        return ser_csv(header) + '\n' + ser_csv(records)
    if L in ('csv-header', 'csv-record'):
        return ','.join(ser_csv(c) for c in k)
    if L == 'raw-field':
        return val_str(n.value)
    if L == 'csv-records':
        return '\n'.join(ser_csv(c) for c in k if c.label != 'nil')
    raise ValueError(L)


def ser_xml(n):
    L, k = n.label, kids_nu(n)
    if L == 'xml-tree':
        return ''.join(ser_xml(c) for c in k)
    if L == 'rec-xml-tree':
        return ser_xml(k[0]) if len(k) == 1 else ser_xml(k[0]) + ser_xml(k[1]) + ser_xml(k[2])
    if L == 'inner-xml-tree':
        return ''.join(ser_xml(c) for c in k)
    if L == 'text':
        return val_str(n.value)
    if L == 'id':
        c = k[0]
        if c.label == 'id-with-prefix':
            a, b = kids_nu(c)
            return val_str(a.value) + ':' + val_str(b.value)
        return val_str(c.value)
    if L in ('xml-open-tag', 'xml-openclose-tag'):
        attrs = ''.join(' ' + ser_xml(c) for c in k[1:])
        return '<' + ser_xml(k[0]) + attrs + ('/>' if L == 'xml-openclose-tag' else '>')
    if L == 'xml-close-tag':
        return '</' + ser_xml(k[0]) + '>'
    if L == 'xml-attribute':
        if k[0].label == 'id':
            return ser_xml(k[0]) + '="' + ser_xml(k[1]) + '"'
        return ser_xml(k[0]) + ' ' + ser_xml(k[1])
    if L in ('xml-attribute-1', 'xml-attribute-2'):
        return ser_xml(k[0])
    raise ValueError(L)


def ser_generic(n):
    if n.value is not None:
        return val_str(n.value)
    return ''.join(ser_generic(c) for c in kids_nu(n))


SERIALIZERS = {'c': ser_c, 'csv': ser_csv, 'xml': ser_xml, 'generic': ser_generic}


def tree_kpaths(n, k, acc):
    def down(n, path):
        if n.label.startswith('_'):
            return
        path = path + [n.label]
        if len(path) == k:
            acc.add('/'.join(path))
            return
        for c in n.kids:
            down(c, path)

    def walk(n):
        down(n, [])
        for c in n.kids:
            walk(c)

    walk(n)


def shape(n):
    ks = kids_nu(n)
    if not ks:
        return n.label
    return '(' + n.label + ' ' + ' '.join(shape(c) for c in ks) + ')'


def analyze(grammar, output, serializer='generic', k=3, duration=None):
    g = Grammar(grammar)
    all_paths = g.kpaths(k)
    serialize = SERIALIZERS[serializer]
    chunks = [c.strip() for c in open(output, errors='replace').read().split('$\n')]
    seen, shapes, lengths = set(), set(), []
    parse_errors = fallbacks = 0
    for c in chunks:
        if not c.startswith('('):
            continue
        toks = tokenize(c)
        # A run cut off by a timeout can leave a partial last input
        if toks.count('(') != toks.count(')'):
            continue
        try:
            t = to_tree(parse_sexp(toks), g)
        except (ValueError, IndexError):
            parse_errors += 1
            continue
        tree_kpaths(t, k, seen)
        shapes.add(shape(t))
        try:
            lengths.append(len(serialize(t)))
        except (ValueError, IndexError):
            fallbacks += 1
            lengths.append(len(ser_generic(t)))
    n = len(lengths)
    r = dict(inputs=n,
             inputs_per_min=round(n / (duration / 60.0), 1) if duration else None,
             k=k,
             coverage_pct=round(100.0 * len(seen & all_paths) / len(all_paths), 2) if all_paths else None,
             covered_paths=len(seen & all_paths), total_paths=len(all_paths),
             mean_length=round(sum(lengths) / n, 2) if n else None,
             distinct_shapes=len(shapes),
             first_input_s=None,
             parse_errors=parse_errors, serializer_fallbacks=fallbacks,
             missing_paths=sorted(all_paths - seen))
    if os.path.exists(output + '.ts'):
        ts = open(output + '.ts').read().split()
        r['first_input_s'] = float(ts[0]) if ts else None
    return r


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument('grammar')
    ap.add_argument('output')
    ap.add_argument('--serializer', choices=sorted(SERIALIZERS), default='generic')
    ap.add_argument('--duration', type=float, help='length of the run in seconds')
    ap.add_argument('-k', type=int, default=3, help='path length for k-path coverage (default 3)')
    ap.add_argument('--missing', action='store_true', help='list the uncovered k-paths')
    ap.add_argument('--json', action='store_true', help='print the results as JSON')
    a = ap.parse_args()
    r = analyze(a.grammar, a.output, a.serializer, a.k, a.duration)
    if not a.missing:
        r.pop('missing_paths')
    if a.json:
        print(json.dumps(r))
        return
    print('inputs:            %d' % r['inputs'])
    if r['inputs_per_min'] is not None:
        print('inputs/min:        %.1f' % r['inputs_per_min'])
    if r['coverage_pct'] is not None:
        print('%d-path coverage:   %.2f%% (%d of %d)' % (r['k'], r['coverage_pct'], r['covered_paths'], r['total_paths']))
    if r['mean_length'] is not None:
        print('mean length:       %.2f' % r['mean_length'])
    print('distinct shapes:   %d' % r['distinct_shapes'])
    if r['first_input_s'] is not None:
        print('first input after: %.2f s' % r['first_input_s'])
    if r['parse_errors'] or r['serializer_fallbacks']:
        print('warning: %d unparsable inputs, %d inputs measured with the generic serializer'
              % (r['parse_errors'], r['serializer_fallbacks']))
    for p in r.get('missing_paths', []):
        print('missing: ' + p)


if __name__ == '__main__':
    main()
