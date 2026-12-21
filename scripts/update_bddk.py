"""Append the latest published BRSA USD bulletin to the tracked history."""
import csv
import re
import ssl
import os
from urllib.parse import urljoin, urlsplit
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


def parse(html, old):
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
    # Identify sections by historical item labels, not HTML table positions.
    # TL and USD tables share labels, so verify magnitudes against stored USD.
    latest = max(date_of(r['Tarih']) for r in old)
    reference = [r for r in old if date_of(r['Tarih']) == latest]
    anchors = {
        SECTIONS[0]: ['Nakit Değerler', 'Zorunlu Karşılıklar', 'Menkul Değerler'],
        SECTIONS[1]: ITEMS,
        SECTIONS[2]: ['Gayrinakdi Kredi ve Yükümlülükler', 'Taahhütler', 'Türev Finansal Araçlar'],
    }
    tables = soup.find_all('table')
    print(f'Bulletin {date}: {len(tables)} HTML tables')
    candidates = {section: [] for section in SECTIONS}
    for i, table in enumerate(tables, 1):
        raw = [[c.get_text(strip=True) for c in tr.find_all(['th', 'td'], recursive=False)]
               for tr in table.find_all('tr') if tr.find_parent('table') is table]
        header = next((j for j, r in enumerate(raw)
                       if len(r) >= 4 and [v.upper() for v in r[1:4]] == ['TP', 'YP', 'TOPLAM']), None)
        if header is None:
            print(f'Table {i}: skipped (no TP/YP/TOPLAM header)')
            continue
        data = [(r[0].lstrip('-').strip(), *map(clean, r[1:4])) for r in raw[header+1:] if len(r) >= 4]
        labels = {r[0] for r in data}
        for section in SECTIONS:
            if not set(anchors[section]).issubset(labels):
                continue
            prev = {r['Kalem']: r for r in reference if r['Bolum'] == section}
            current = {r[0]: r for r in data}
            ratios = []
            for label in anchors[section]:
                try:
                    ratios.append(float(current[label][3]) / float(prev[label]['TOPLAM']))
                except (KeyError, ValueError, ZeroDivisionError):
                    raise ValueError(f'Cannot verify USD scale for {section}: {label}')
            # Conservative continuity guard: reject TL-scale values and ambiguities.
            plausible = all(0.5 <= ratio <= 2.0 for ratio in ratios)
            print(f'Table {i}: {section}; ratios to stored USD totals: {ratios}; USD-scale match={plausible}')
            if plausible:
                candidates[section].append((i, data))
    rows = []
    for section in SECTIONS:
        if len(candidates[section]) != 1:
            raise ValueError(f'Expected one USD-scale table for {section}, found {len(candidates[section])}; refusing to modify history')
        i, data = candidates[section][0]
        print(f'Selected table {i}: {section}')
        for label, tp, yp, total in data:
            rows.append(dict(zip(COLS, [date.strftime('%d/%m/%Y'), section, label, tp, yp, total])))
    deposits(rows)
    return date, rows


def download_bulletin(session):
    """Prefer verified HTTPS; allow a narrowly scoped BRSA fallback."""
    headers = {'User-Agent': 'Mozilla/5.0', 'Accept-Language': 'tr-TR,tr;q=0.9'}
    bundles = [('Requests default', True)]
    for path in (os.environ.get('BRSA_CA_BUNDLE'), ssl.get_default_verify_paths().cafile,
                 '/etc/ssl/certs/ca-certificates.crt'):
        if path and Path(path).is_file() and path not in [v for _, v in bundles]:
            bundles.append((path, path))

    def fetch(verify):
        target = URL
        for _ in range(6):
            response = session.get(target, headers=headers, timeout=(20, 60),
                                   verify=verify, allow_redirects=False)
            if not response.is_redirect:
                response.raise_for_status()
                response.encoding = 'utf-8'
                return response
            target = urljoin(response.url, response.headers['Location'])
            parsed = urlsplit(target)
            if (parsed.scheme != 'https' or parsed.hostname != 'www.bddk.org.tr'
                    or parsed.port not in (None, 443) or parsed.username or parsed.password):
                raise requests.exceptions.RequestException(f'Unexpected BRSA redirect: {target}')
        raise requests.exceptions.TooManyRedirects('BRSA redirect limit exceeded')

    errors = []
    for label, verify in bundles:
        try:
            print(f'BRSA HTTPS attempt: {URL}; CA bundle: {label}', flush=True)
            response = fetch(verify)
            print(f'BRSA HTTPS verified: {response.url}', flush=True)
            return response
        except requests.exceptions.SSLError as exc:
            if 'CERTIFICATE_VERIFY_FAILED' not in str(exc).upper():
                raise
            errors.append(str(exc))
            print(f'BRSA certificate verification failed: {exc}', flush=True)
    if os.environ.get('BRSA_ALLOW_UNVERIFIED_TLS', '1') != '1':
        raise RuntimeError('BRSA verified HTTPS failed; unverified fallback disabled.\n' + '\n'.join(errors))
    print('::warning::BRSA certificate verification failed for all CA bundles. '
          'Using unverified HTTPS for www.bddk.org.tr only; server identity is not authenticated.', flush=True)
    response = fetch(False)
    print(f'BRSA unverified HTTPS download completed: {response.url}', flush=True)
    return response


def update():
    with PATH.open(encoding='utf-8-sig', newline='') as f:
        reader = csv.DictReader(f)
        if reader.fieldnames != COLS:
            raise ValueError('Unexpected history columns')
        old = list(reader)
    with requests.Session() as session:
        response = download_bulletin(session)
        date, rows = parse(response.text, old)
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
