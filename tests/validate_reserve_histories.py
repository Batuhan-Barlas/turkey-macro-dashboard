"""Validate the persistent inputs, independently of the snapshot."""
import csv
import math
from datetime import date
from pathlib import Path

root = Path(__file__).resolve().parents[1]
with (root / 'inputs/weekly_reserves.csv').open(encoding='utf-8', newline='') as f:
    urdl = list(csv.DictReader(f))
with (root / 'inputs/reserve_swaps.csv').open(encoding='utf-8', newline='') as f:
    swaps = list(csv.DictReader(f))
assert urdl and swaps
required = {'II.2', 'II.3', 'II.3.e.i', 'II.3.e.ii', 'II.3.f.i', 'II.3.f.ii'}
by_date = {}
for r in urdl:
    d = r['date']
    assert date.fromisoformat(d) <= date.fromisoformat(r['publication_date'])
    v = float(r['value'])
    assert math.isfinite(v)
    items = by_date.setdefault(d, {})
    assert r['series_id'] not in items, (d, r['series_id'])
    items[r['series_id']] = v
    if r['series_id'] in required:
        assert r['unit'] == 'million_usd'
for d, items in by_date.items():
    assert required <= items.keys(), d
seen = []
for r in swaps:
    d = r['time']
    date.fromisoformat(d)
    seen.append(d)
    local, foreign, total, right, wrong = (float(r[k]) for k in ('Swaps with Local Banks','Swaps with Foreign CBs','Total Swaps','Local_right','Local_wrong'))
    assert all(map(math.isfinite, (local, foreign, total, right, wrong)))
    # Supplied historical workbook has rounding differences up to 0.00011 bn.
    assert math.isclose(local, right-wrong, abs_tol=0.0002), d
    assert math.isclose(total, local+foreign, abs_tol=0.0002), d
    if d in by_date:
        items = by_date[d]
        assert math.isclose(total, -(items['II.2']+items['II.3'])/1000, abs_tol=1e-8), d
assert seen == sorted(set(seen))
print(f'Validated {len(urdl)} URDL observations, {len(by_date)} weeks and {len(swaps)} swap rows.')
