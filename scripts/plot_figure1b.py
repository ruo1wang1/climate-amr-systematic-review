#!/usr/bin/env python3
"""Render the evidence-composition diagram from aggregate node and link counts."""
import csv
import os
import sys
from collections import defaultdict
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
os.environ.setdefault('MPLCONFIGDIR', str(ROOT / '.mplcache'))
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.path import Path as MplPath
from matplotlib.patches import PathPatch, Rectangle
from matplotlib.colors import to_rgba


def read_csv(name):
    with (ROOT / 'data' / name).open(encoding='utf-8', newline='') as handle:
        return list(csv.DictReader(handle))


nodes = read_csv('figure1b_nodes.csv')
links = read_csv('figure1b_links.csv')
if len(nodes) != 19 or any(int(row['studies']) < 0 for row in nodes):
    raise ValueError('Unexpected node table')
groups = [nodes[:6], nodes[6:12], nodes[12:]]
palette = [
    '#91CC75', '#5470C6', '#FAC858', '#73C0DE', '#EE6666', '#9A60B4',
    '#F28E2B', '#4CAF50', '#00BCD4', '#EE6666', '#E53935', '#5B8DBE',
    '#E57373', '#1E88E5', '#5C6BC0', '#8D6E63', '#F2C94C', '#AB47BC', '#90CAF9',
]
colors = dict(zip((node['name'] for node in nodes), palette))
index = {row['name']: (i, j) for i, col in enumerate(groups) for j, row in enumerate(col)}
flow_in, flow_out = defaultdict(int), defaultdict(int)
for link in links:
    a, b, value = link['source'], link['target'], int(link['studies'])
    if a not in index or b not in index or index[b][0] != index[a][0] + 1 or value <= 0:
        raise ValueError(f'Invalid link: {link}')
    flow_out[a] += value
    flow_in[b] += value

size = {n['name']: max(flow_in[n['name']], flow_out[n['name']]) for n in nodes}
gap, top, bottom = .026, .90, .045
scale = min((top - bottom - gap * (len(col) - 1)) /
            sum(size[n['name']] for n in col) for col in groups)
xpos = [.025, .425, .825]
width = .018
pos = {}
for c, col in enumerate(groups):
    occupied = sum(size[n['name']] * scale for n in col) + gap * (len(col) - 1)
    y = (top + bottom + occupied) / 2
    for node in col:
        height = size[node['name']] * scale
        pos[node['name']] = (xpos[c], y - height, height)
        y -= height + gap

fig, ax = plt.subplots(figsize=(16, 9))
ax.set_xlim(0, 1.16)
ax.set_ylim(0, 1)
ax.axis('off')
ax.text(.025, .955, 'Study design', fontsize=15, weight='bold')
ax.text(.425, .955, 'Climate factor', fontsize=15, weight='bold')
ax.text(.825, .955, 'Sample source', fontsize=15, weight='bold')

cursor_out = {n['name']: pos[n['name']][1] for n in nodes}
cursor_in = cursor_out.copy()
for link in sorted(links, key=lambda l: (index[l['source']], index[l['target']])):
    src, dst, val = link['source'], link['target'], int(link['studies'])
    h = val * scale
    x0, x1 = pos[src][0] + width, pos[dst][0]
    y0, y1 = cursor_out[src], cursor_in[dst]
    cursor_out[src] += h
    cursor_in[dst] += h
    mid = (x0 + x1) / 2
    vertices = [(x0, y0), (mid, y0), (mid, y1), (x1, y1),
                (x1, y1 + h), (mid, y1 + h), (mid, y0 + h), (x0, y0 + h), (x0, y0)]
    codes = [MplPath.MOVETO, MplPath.CURVE4, MplPath.CURVE4, MplPath.CURVE4,
             MplPath.LINETO, MplPath.CURVE4, MplPath.CURVE4, MplPath.CURVE4,
             MplPath.CLOSEPOLY]
    ax.add_patch(PathPatch(MplPath(vertices, codes), facecolor=to_rgba(colors[src], .26),
                           edgecolor='none', zorder=1))

for col in groups:
    for n in col:
        x, y, h = pos[n['name']]
        ax.add_patch(Rectangle((x, y), width, h, facecolor=colors[n['name']], edgecolor='white',
                               linewidth=.5, zorder=3))
        ax.text(x + width + .004, y + h / 2,
                f"{n['display']}  n={n['studies']} ({int(n['studies']) / 260:.1%})",
                fontsize=7.5, va='center', color='#1F2D4D', zorder=4,
                bbox={'facecolor': 'white', 'alpha': .65, 'edgecolor': 'none', 'pad': .5})

output = Path(sys.argv[1]) if len(sys.argv) > 1 else ROOT / 'figures'
output.mkdir(parents=True, exist_ok=True)
for suffix in ('pdf', 'png', 'svg'):
    fig.savefig(output / f'Figure1B.{suffix}', dpi=300, bbox_inches='tight')
plt.close(fig)
