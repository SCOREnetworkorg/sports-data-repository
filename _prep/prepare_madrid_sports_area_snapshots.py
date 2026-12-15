"""Build a teaching subset from two City of Madrid snapshots."""
import csv
from pathlib import Path
import sys

columns = {
    'record_id': 'ID', 'district_code': 'COD_DISTRITO',
    'district': 'DISTRITO', 'classification': 'DESC_CLASIFICACION',
    'recorded_status': 'ESTADO', 'listed_elements': 'TOTAL_ELEM',
}

def project(year, path):
    with Path(path).open(encoding='utf-8-sig', newline='') as source:
        records = csv.DictReader(source, delimiter=';')
        assert set(columns.values()).issubset(records.fieldnames)
        rows = [{'snapshot_year': year, **{key: row[name] for key, name in columns.items()}} for row in records]
    assert len({row['record_id'] for row in rows}) == len(rows)
    assert all(row['record_id'].strip() for row in rows)
    return rows

older, newer, destination = sys.argv[1:]
rows = project('2025', older) + project('2026', newer)
with Path(destination).open('w',encoding='utf-8',newline='') as output:
    writer = csv.DictWriter(output, fieldnames=['snapshot_year', *columns], lineterminator='\n')
    writer.writeheader()
    writer.writerows(rows)
