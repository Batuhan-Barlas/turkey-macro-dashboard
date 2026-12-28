"""Validate original Turkey snapshot contract, with explicit W extension."""
import datetime as dt, json, math, re, sys
from pathlib import Path
p = Path(sys.argv[1])
j=json.loads(p.read_text(encoding='utf-8'))
assert isinstance(j.get('origen'),dict)
required = {'titulo_serie','subtitulo_descripcion','transformacion_y_calculo','fuente','frecuencia_y_cobertura_temporal','tipo_grafico','bloque','área','frecuencia','unidad','observaciones'}
core = {'COMMERCIAL','CONSUMER','GPL','AUTO','MORTGAGE','DEPOSIT','FUNDING','REPO','COMM_SPREAD','CONS_SPREAD','CPI_HEADLINE','CPI_CORE_B','CPI_CORE_C','CPI_GOODS','CPI_SERVICES'} | {x+s for x in ('BOP_CAD','BOP_FIN','BOP_NEO','BOP_RES','TRADE_EXPORT','TRADE_IMPORT','TRADE_BALANCE') for s in ('','_12M')}
core |= {'TREND_'+x for x in ('CPI','CORE_B','CORE_C','GOODS','SERVICES')}
core |= {'RES_'+x for x in (
    'FOREIGN_ASSETS','GROSS','OFFICIAL','FX_HQLA','CASH','DEPOSITS','SECURITIES',
    'GOLD','SDR','NON_INT_GOLD','LEGAL_CLAIMS','OTHER_ASSETS','TOTAL_LIABILITIES',
    'GROSS_INT_LIABILITIES','RR_CASH','RR_GOLD','DOMESTIC_BANKS',
    'FOREIGN_CITIZENS_LETTERS','FOREIGN_BANKS','SDR_LIABILITY',
    'TREASURY_DEPOSITS','GROSS_TREASURY_DEPOSITS','NEG_SDR','OTHER_LIABILITIES',
    'NET_FX','NET','SWAPS_LOCAL','SWAPS_FOREIGN','SWAPS_TOTAL',
    'NET_FX_EX_SWAPS','NET_EX_SWAPS','FOREIGN_ASSETS_DAILY','NET_FX_DAILY',
    'NET_FX_EX_SWAPS_DAILY','FX_LIABILITIES_DECOMP','FX_SWAP_DECOMP',
    'NET_FX_DECOMP',
    'GOLD_LIABILITIES_DECOMP','GOLD_SWAP_DECOMP',
    'NET_GOLD_DECOMP','FX_GOLD_POSITION_CHECK'
)}
if '--legacy' not in sys.argv:
    core |= {'LOWER_BAND', 'UPPER_BAND',
             'LABOUR_FORCE_PARTICIPATION_RATE','EMPLOYMENT_RATE','UNEMPLOYMENT_RATE',
             'TOTAL_UNDERUTILIZATION_RATE','POTENTIAL_LF_AND_UNEMPLOYMENT'}
missing = sorted({'TR_' + x for x in core} - j['series'].keys())

assert not missing, (
    'Missing mandatory source series: ' + ', '.join(missing)
)
for k,s in j['series'].items():
    assert re.fullmatch(r'[A-Za-z0-9_-]+',k) and required<=s.keys(),k
    assert s['frecuencia'] in ('Diaria','Semanal','Mensual','Trimestral','D','W','M','Q'),k
    obs=s['observaciones']; assert len(obs)>0,k
    dates=[]
    for day,v in obs:
        d=dt.date.fromisoformat(day); assert d<=dt.date.today(),(k,day)
        assert type(v) in (float,int) and math.isfinite(v),k
        if s['frecuencia'] in ('M','Mensual'): assert d.day==1,k
        dates.append(d)
    if k in {'TR_LABOUR_FORCE_PARTICIPATION_RATE','TR_EMPLOYMENT_RATE',
             'TR_UNEMPLOYMENT_RATE','TR_TOTAL_UNDERUTILIZATION_RATE',
             'TR_POTENTIAL_LF_AND_UNEMPLOYMENT'}:
        assert s['frecuencia'] == 'Mensual' and s['unidad'] == '%', k
        assert all(0 <= v <= 100 for _,v in obs), k
    assert dates==sorted(set(dates)),k
print(f'Validated {len(j["series"])} series; no empty or duplicate observations.')
# The FX and gold chart positions must jointly equal the unchanged table benchmark.
def observations(series_id):
    return dict(j['series']['TR_' + series_id]['observaciones'])
net_fx = observations('RES_NET_FX_DECOMP')
net_gold = observations('RES_NET_GOLD_DECOMP')
benchmark = observations('RES_NET_FX_EX_SWAPS')
common_dates = set(net_fx) & set(net_gold) & set(benchmark)
assert common_dates, 'No common dates for reserve position reconciliation'
gaps = {
    d: net_fx[d] + net_gold[d] - benchmark[d]
    for d in common_dates
}
worst_date = max(gaps, key=lambda d: abs(gaps[d]))
print(f"Largest FX + Gold gap: {gaps[worst_date]:.6f} USD bn on {worst_date}")

for sid in (
    'RES_NET_FX_DECOMP', 'RES_NET_GOLD_DECOMP', 'RES_NET_FX_EX_SWAPS',
    'RES_FX_HQLA', 'RES_FX_LIABILITIES_DECOMP', 'RES_FX_SWAP_DECOMP',
    'RES_GOLD', 'RES_GOLD_LIABILITIES_DECOMP', 'RES_GOLD_SWAP_DECOMP',
    'RES_SWAPS_TOTAL'
):
    vals = dict(j['series']['TR_' + sid]['observaciones'])
    print(sid, vals.get(worst_date))
assert all(math.isclose(net_fx[d] + net_gold[d], benchmark[d], abs_tol=1e-8)
           for d in common_dates), 'FX plus gold position does not match ex-swaps benchmark'
print('FX and gold decomposition reconciles to the unchanged ex-swaps table series.')
# Corridor is mandatory for new builds; legacy snapshots may omit both bands.
band_ids = {'TR_LOWER_BAND', 'TR_UPPER_BAND'}
if band_ids & j['series'].keys():
    assert band_ids <= j['series'].keys(), 'Incomplete interest rate corridor'
    for id in band_ids:
        assert j['series'][id]['frecuencia'] in ('D','Diaria'), id
    lower = dict(j['series']['TR_LOWER_BAND']['observaciones'])
    upper = dict(j['series']['TR_UPPER_BAND']['observaciones'])
    assert lower.keys() == upper.keys(), 'Corridor dates differ'
    assert all(lower[d] <= upper[d] for d in lower), 'Invalid interest rate corridor'
    dates = [dt.date.fromisoformat(d) for d in lower]
    assert all((b-a).days == 1 for a,b in zip(dates, dates[1:])), 'Corridor daily coverage has gaps'
    print('CBRT interest rate corridor validated.')
# GDP is mandatory for new builds; --legacy permits checking the unchanged input snapshot.
if '--legacy' not in sys.argv:
    gdp = j['series']
    def values(id):
        s = gdp['TR_'+id]
        assert s['frecuencia'] in ('Q','Trimestral'), id
        result = dict(s['observaciones'])
        assert all(dt.date.fromisoformat(d).day==1 and dt.date.fromisoformat(d).month in (1,4,7,10) for d in result), id
        return result
    yoy = values('GDP_YOY')
    values('GDP_QOQ_SCA')
    for side, items in [('DEMAND', ['CONSUMPTION','INVESTMENT','GOVERNMENT','NET_EXPORTS','RESIDUAL']), ('SUPPLY',['AGRICULTURE','INDUSTRY','CONSTRUCTION','SERVICES','RESIDUAL'])]:
        parts = [values('GDP_'+side+'_'+i) for i in items]
        assert all(set(p)==set(parts[0]) for p in parts), side
        assert max(parts[0]) == max(yoy), (side,'latest quarter incomplete')
        for day in parts[0]:
            assert day in yoy and math.isclose(sum(p[day] for p in parts),yoy[day],abs_tol=1e-8), (side,day)
    print('GDP quarterly dates and contribution reconciliation validated.')

# BRSA: compare all three daily series against the persisted source CSV.
if '--legacy' not in sys.argv:
    import csv
    history = Path(__file__).resolve().parents[1] / 'inputs/bddk_USD.csv'
    deposits = {}
    with history.open(encoding='utf-8-sig', newline='') as f:
        for row in csv.DictReader(f):
            if row['Bolum'] != 'PASİFLER' or row['Kalem'] not in ('Vadeli Mevduat', 'Vadesiz Mevduat'):
                continue
            day = dt.datetime.strptime(row['Tarih'], '%d/%m/%Y').date().isoformat()
            parts = deposits.setdefault(day, {})
            assert row['Kalem'] not in parts, (day, 'Duplicate deposit row')
            parts[row['Kalem']] = (float(row['YP']), float(row['TOPLAM']))
    ids = ['FX_TIME_DEPOSITS', 'FX_DEMAND_DEPOSITS', 'DEPOSIT_DOLLARIZATION']
    actual = []
    for id in ids:
        s = j['series']['TR_'+id]
        assert s['frecuencia'] == 'Diaria', id
        assert s['unidad'] == ('%' if id == ids[-1] else 'USD bn'), id
        actual.append(dict(s['observaciones']))
        if id != ids[-1]:
            assert set(actual[-1]) == set(deposits), id
    ratios = {}
    for day, parts in deposits.items():
        a, b = parts['Vadeli Mevduat'], parts['Vadesiz Mevduat']
        ratios[dt.date.fromisoformat(day)] = 100*(a[0]+b[0])/(a[1]+b[1])
        assert 0 <= ratios[dt.date.fromisoformat(day)] <= 100, day
        for values, v in zip(actual[:2], [a[0]/1000, b[0]/1000]):
            assert math.isclose(values[day], v, rel_tol=1e-10, abs_tol=1e-10), day
    expected_ma = {}
    for day in sorted(ratios):
        start = day - dt.timedelta(days=13)
        if start < min(ratios):
            continue
        window = [ratios[d] for d in sorted(ratios) if start <= d <= day]
        expected_ma[day.isoformat()] = sum(window)/len(window)
    assert expected_ma and actual[2].keys() == expected_ma.keys(), 'Dollarization MA dates'
    for day, v in expected_ma.items():
        assert math.isclose(actual[2][day], v, rel_tol=1e-10, abs_tol=1e-10), (day, 'Dollarization MA')
    print(f'BRSA deposits and dollarization validated: {len(deposits)} dates.')
