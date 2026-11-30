"""Append the latest published BRSA USD bulletin to the tracked history."""
import csv
import re
from datetime import datetime
from pathlib import Path
from zoneinfo import ZoneInfo

import requests
from bs4 import BeautifulSoup

URL = 'https://www.bddk.org.tr/BultenGunluk'
PATH = Path('inputs/bddk_USD.csv')
COLS = ['Tarih', 'Bolum', 'Kalem', 'TP', 'YP', 'TOPLAM']
SECTIONS = ['AKTİFLER', 'PASİFLER', 'BİLANÇO DIŞI KALEMLER']
ITEMS = ['Vadeli Mevduat', 'Vadesiz Mevduat']
MONTHS = dict(zip('Ocak Şubat Mart Nisan Mayıs Haziran Temmuz Ağustos Eylül Ekim Kasım Aralık'.split(), range(1, 13)))


def date_of(value):
    return datetime.strptime(value, '%d/%m/%Y').date()


def clean(value):
    value = value.strip()
    if re.fullmatch(r'-?\d{1,3}(?:\.\d{3})+', value):
        return value.replace('.', '')
    return value


def deposits(rows):
    selected = [r for r in rows if r['Bolum'] == SECTIONS[1] and r['Kalem'] in ITEMS]
    if sorted(r['Kalem'] for r in selected) != sorted(ITEMS):
        raise ValueError('Expected exactly one row per deposit type')
    import math
    for r in selected:
        yp, total = float(r['YP']), float(r['TOPLAM'])
        if not (math.isfinite(yp) and math.isfinite(total) and 0 <= yp <= total and total > 0):
            raise ValueError('Invalid deposit values')
    return selected


def parse(html):
    soup = BeautifulSoup(html, 'html.parser')
    tag = soup.find(string=re.compile(r'Tarih:\s*\d'))
    if not tag:
        raise ValueError('Bulletin date not found')
    match = re.search(r'Tarih:\s*(\d+)\s+(\S+)\s+(\d{4})', str(tag))
    if not match:
        raise ValueError('Invalid bulletin date')
    day, month, year = match.groups()
    date = datetime(int(year), MONTHS[month], int(day)).date()
    if date > datetime.now(ZoneInfo('Europe/Istanbul')).date():
        raise ValueError('Future bulletin date')
    tables = soup.find_all('table')
    if len(tables) != 6:
        raise ValueError(f'Expected six bulletin tables, got {len(tables)}')
    rows = []
    for section, table in zip(SECTIONS, tables[3:6]):
        raw = [[c.get_text(strip=True) for c in tr.find_all(['th', 'td'])] for tr in table.find_all('tr')]
        raw = [r for r in raw if r]
        if not raw or len(raw[0]) < 4 or [v.upper() for v in raw[0][1:4]] != ['TP', 'YP', 'TOPLAM']:
            raise ValueError(f'Unexpected table header: {section}')
        # Original notebook uses the second set of three tables (USD million).
        for r in raw[1:]:
            if len(r) < 4:
                continue
            rows.append(dict(zip(COLS, [date.strftime('%d/%m/%Y'), section, r[0].lstrip('-').strip(), *map(clean, r[1:4])])))
    deposits(rows)
    return date, rows


def update():
    with PATH.open(encoding='utf-8-sig', newline='') as f:
        reader = csv.DictReader(f)
        if reader.fieldnames != COLS:
            raise ValueError('Unexpected history columns')
        old = list(reader)
    with requests.Session() as session:
        response = session.get(URL, headers={'User-Agent': 'Mozilla/5.0', 'Accept-Language': 'tr-TR,tr;q=0.9'}, timeout=(20, 60))
        response.raise_for_status()
        response.encoding = 'utf-8'
        date, rows = parse(response.text)
    latest = max(date_of(r['Tarih']) for r in old)
    if date <= latest:
        print(f'No new bulletin: {date}; latest stored: {latest}')
        return
    tmp = PATH.with_suffix('.tmp')
    with tmp.open('w', encoding='utf-8-sig', newline='') as f:
        writer = csv.DictWriter(f, fieldnames=COLS, lineterminator='\n')
        writer.writeheader()
        writer.writerows(old + rows)
    tmp.replace(PATH)
    print(f'Appended bulletin {date}: {len(rows)} rows')


if __name__ == '__main__':
    update()
