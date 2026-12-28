#!/usr/bin/env python3
#
# Copyright (c) 2019-2026 Mathias Doenitz
#
# This Source Code Form is subject to the terms of the Mozilla Public
# License, v. 2.0. If a copy of the MPL was not distributed with this
# file, You can obtain one at http://mozilla.org/MPL/2.0/.
#
# Renders the "JSON Decoding Performance" chart of the docs (`site/.../borer-core/JSON-performance.md`)
# as a static SVG from stored JMH result files (see `benchmarks/AGENTS.md`).
#
# For each competitor it shows the factor by which borer's `decodeModel` throughput exceeds the library's
# over the 18 JSON files: the average (arithmetic mean of the per-file factors, like `benchmarkResults`)
# plus the min-max range.
#
# Usage (from the repo root, all arguments optional):
#   python3 benchmarks/gen_svg.py [--borer <results.json>] [--others <results.json>] [--out <chart.svg>]
#
# When rendering from new result files, update BORER_VERSION and LIBS below to the versions the results were
# measured with (see the `.meta.txt` sidecar and `build.sbt` at the respective commit).

import argparse, json, math, os, statistics

BORER_VERSION = '2.0.0'

# (benchmark class prefix, display name, measured version)
LIBS = [
    ('Circe', 'Circe', '0.14.17'),
    ('UPickle', 'µPickle', '4.4.3'),
    ('Jackson', 'Jackson', 'jackson-module-scala 3.3.0'),
    ('JsoniterScala', 'jsoniter-scala', '2.43.0'),
]

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
RESULTS = os.path.join(ROOT, 'benchmarks', 'results')

parser = argparse.ArgumentParser(description='Render the JSON decoding benchmark chart for the docs.')
parser.add_argument('--borer', default=os.path.join(RESULTS, '2026-12-08_2ede96a-borer-only.json'),
                    help="JMH result file to take borer's numbers from")
parser.add_argument('--others', default=os.path.join(RESULTS, '2026-11-17_6b921a8.json'),
                    help="JMH result file to take the other libraries' numbers from")
parser.add_argument('--out', default=os.path.join(ROOT, 'site', 'src', 'main', 'paradox', 'assets', 'images',
                                                  'benchmark-results.svg'))
args = parser.parse_args()


def decode_model_scores(path):
    """library -> fileName -> score of the `decodeModel` benchmarks in a JMH result file"""
    scores = {}
    for e in json.load(open(path)):
        b = e['benchmark']
        if 'ModelBenchmark.' in b and b.endswith('.decodeModel'):
            lib = b.split('.')[-2][:-len('ModelBenchmark')]
            scores.setdefault(lib, {})[e['params']['fileName']] = e['primaryMetric']['score']
    return scores


borer = decode_model_scores(args.borer)['Borer']
others = decode_model_scores(args.others)
files = sorted(borer)

rows = []
for key, name, ver in LIBS:
    lib = others[key]
    missing = set(files) - set(lib)
    if missing:
        raise SystemExit(f'{key} has no decodeModel results for {sorted(missing)} in {args.others}')
    factors = [(n, borer[n] / lib[n]) for n in files]
    rows.append(dict(name=name, ver=ver, avg=statistics.mean(v for _, v in factors),
                     mn=min(factors, key=lambda x: x[1]), mx=max(factors, key=lambda x: x[1])))

# layout (viewBox units), log-scaled x-axis
W, L, R = 760, 190, 96
rowH = 62
plotTop = 134
H = plotTop + len(rows) * rowH + 44
xmin, xmax = 0.4, 4.0
TICKS = [0.5, 0.75, 1, 1.5, 2, 3, 4]


def lx(v):
    return L + (math.log(v) - math.log(xmin)) / (math.log(xmax) - math.log(xmin)) * (W - L - R)


def f2(v):
    return f'{v:.2f}'


# the docs theme is light-only, the series color is the site's primary indigo
C = dict(text='#191919', text2='#666666', grid='#e6e6e6', ref='#191919', s1='#3f51b5', bg='#ffffff')

o = []
a = o.append
a(f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" width="100%" role="img" aria-labelledby="t d" '
  f'font-family="Roboto, \'Helvetica Neue\', Helvetica, Arial, sans-serif">')
a('<title id="t">JSON Decoding Performance</title>')
a(f'<desc id="d">How many times faster borer {BORER_VERSION} decodes raw JSON bytes into a case-class model than other '
  'libraries, over 18 real-world JSON files. Average factors: ' +
  ', '.join(f"{r['name']} {f2(r['avg'])} (min {f2(r['mn'][1])}, max {f2(r['mx'][1])})" for r in rows) + '.</desc>')
a(f'<rect width="{W}" height="{H}" fill="{C["bg"]}"/>')
a(f'<text x="8" y="30" font-size="22" font-weight="700" fill="{C["text"]}">JSON Decoding Performance</text>')
a(f'<text x="8" y="56" font-size="14" fill="{C["text2"]}">Speed-up factor of borer {BORER_VERSION} over other libraries '
  f'when decoding 18 diverse, real-world JSON files</text>')
a(f'<text x="8" y="76" font-size="14" fill="{C["text2"]}">into case-class models (borer\'s throughput ÷ library\'s '
  f'throughput, so &gt; 1× means borer is faster)</text>')

# key
ky = 98
a(f'<circle cx="14" cy="{ky}" r="6" fill="{C["s1"]}"/>'
  f'<text x="26" y="{ky + 4}" font-size="12.5" fill="{C["text2"]}">average over the 18 files</text>')
a(f'<g stroke="{C["s1"]}" stroke-width="2"><line x1="200" y1="{ky}" x2="226" y2="{ky}"/>'
  f'<line x1="200" y1="{ky - 5}" x2="200" y2="{ky + 5}"/><line x1="226" y1="{ky - 5}" x2="226" y2="{ky + 5}"/></g>')
a(f'<text x="234" y="{ky + 4}" font-size="12.5" fill="{C["text2"]}">range: slowest to fastest file</text>')

# grid, axis and the 1× reference line
gy0, gy1 = plotTop - 6, plotTop + len(rows) * rowH
for t in TICKS:
    x = lx(t)
    if t == 1:
        a(f'<line x1="{x:.1f}" y1="{gy0}" x2="{x:.1f}" y2="{gy1}" stroke="{C["ref"]}" stroke-width="1.5" '
          f'stroke-dasharray="4 3"/>')
    else:
        a(f'<line x1="{x:.1f}" y1="{gy0}" x2="{x:.1f}" y2="{gy1}" stroke="{C["grid"]}" stroke-width="1"/>')
    a(f'<text x="{x:.1f}" y="{gy1 + 20}" text-anchor="middle" font-size="12" fill="{C["text2"]}">{t:g}×</text>')
a(f'<text x="{lx(1) - 6:.1f}" y="{plotTop - 12}" text-anchor="end" font-size="12" fill="{C["text2"]}">'
  f'← library faster</text>')
a(f'<text x="{lx(1) + 6:.1f}" y="{plotTop - 12}" font-size="12" fill="{C["text2"]}">borer faster →</text>')
a(f'<text x="{W - R + 18}" y="{plotTop - 12}" font-size="12" fill="{C["text2"]}">average</text>')

# one row per library
for i, r in enumerate(rows):
    yc = plotTop + i * rowH + rowH / 2
    if i:
        a(f'<line x1="8" y1="{yc - rowH / 2:.1f}" x2="{W - 8}" y2="{yc - rowH / 2:.1f}" stroke="{C["grid"]}" '
          f'stroke-width="1"/>')
    a(f'<text x="8" y="{yc - 3:.1f}" font-size="14" font-weight="700" fill="{C["text"]}">{r["name"]}</text>')
    a(f'<text x="8" y="{yc + 14:.1f}" font-size="11.5" fill="{C["text2"]}">{r["ver"]}</text>')
    x0, x1, xa = lx(r['mn'][1]), lx(r['mx'][1]), lx(r['avg'])
    a(f'<g stroke="{C["s1"]}" stroke-width="2"><line x1="{x0:.1f}" y1="{yc:.1f}" x2="{x1:.1f}" y2="{yc:.1f}"/>'
      f'<line x1="{x0:.1f}" y1="{yc - 7:.1f}" x2="{x0:.1f}" y2="{yc + 7:.1f}"/>'
      f'<line x1="{x1:.1f}" y1="{yc - 7:.1f}" x2="{x1:.1f}" y2="{yc + 7:.1f}"/></g>')
    a(f'<circle cx="{xa:.1f}" cy="{yc:.1f}" r="7.5" fill="{C["s1"]}" stroke="{C["bg"]}" stroke-width="2"/>')
    a(f'<text x="{x0 - 9:.1f}" y="{yc + 4:.1f}" text-anchor="end" font-size="12" fill="{C["text2"]}">'
      f'{f2(r["mn"][1])}</text>')
    a(f'<text x="{x1 + 9:.1f}" y="{yc + 4:.1f}" font-size="12" fill="{C["text2"]}">{f2(r["mx"][1])}</text>')
    a(f'<text x="{W - R + 18}" y="{yc + 5:.1f}" font-size="15" font-weight="700" fill="{C["text"]}">'
      f'{f2(r["avg"])}×</text>')
a('</svg>')

with open(args.out, 'w') as out:
    out.write('\n'.join(o) + '\n')

print(f'Wrote {args.out}')
for r in rows:
    print(f"  {r['name']:15} avg {f2(r['avg'])}  min {f2(r['mn'][1])} ({r['mn'][0]})  max {f2(r['mx'][1])} ({r['mx'][0]})")
