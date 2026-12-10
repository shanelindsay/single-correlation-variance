#!/usr/bin/env python3
"""Append curated task metadata while preserving every original CSV byte.

Usage: python3 scripts/add_task_metadata.py [data/matrices.csv]
The separate data/task_metadata.csv is keyed by matrix_id. It records study
source tags, the curated family, a source URL and evidence rationale.
The script refuses changed/missing IDs or mismatched provenance.
"""
import argparse
import csv
import io
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
FIELDS = ["source_tags", "task_family"]


def add_metadata(path, mapping):
    with mapping.open(newline='', encoding='utf-8') as handle:
        records = list(csv.DictReader(handle))
    by_id = {row['matrix_id']: row for row in records}
    if len(by_id) != len(records):
        raise ValueError('Duplicate matrix IDs in task metadata')
    raw = path.read_bytes()
    lines = raw.splitlines(keepends=True)
    reader = csv.DictReader(io.StringIO(raw.decode('utf-8'), newline=''))
    rows = list(reader)
    keys = [r['matrix_id'] for r in rows]
    if len(keys) != len(set(keys)) or set(keys) != set(by_id):
        raise ValueError('Matrix ID set differs from curated task metadata; review task_metadata.csv')
    for r in rows:
        m = by_id[r['matrix_id']]
        if any(r[k] != m[k] for k in ('citation_key', 'source')) or not m['task_family']:
            raise ValueError(f"Missing or mismatched provenance for {r['matrix_id']}")
    if reader.fieldnames[-2:] == FIELDS:
        if any(any(r[k] != by_id[r['matrix_id']][k] for k in FIELDS) for r in rows):
            raise ValueError('Existing metadata differs from the curated mapping; review before replacing')
        return
    if any(k in reader.fieldnames for k in FIELDS):
        raise ValueError('Unexpected partial task metadata columns')
    if len(lines) != len(rows) + 1:
        raise ValueError('CSV contains multiline fields; review the byte-preserving append operation')

    def append(line, fields):
        suffix = b'\r\n' if line.endswith(b'\r\n') else b'\n' if line.endswith(b'\n') else b'\r' if line.endswith(b'\r') else b''
        original = line[:-len(suffix)] if suffix else line
        buf = io.StringIO(newline='')
        csv.writer(buf, lineterminator='\n').writerow(fields)
        return original + b',' + buf.getvalue().rstrip('\n').encode('utf-8') + suffix

    out = [append(lines[0], FIELDS)]
    out.extend(append(line, [by_id[key][field] for field in FIELDS]) for line, key in zip(lines[1:], keys))
    new = b''.join(out)
    # Verify the old CSV cells and order before writing it.
    parsed = list(csv.DictReader(io.StringIO(new.decode('utf-8'), newline='')))
    if any({k: v for k, v in r.items() if k not in FIELDS} != old for r, old in zip(parsed, rows)):
        raise ValueError('The append would change an existing cell')
    path.write_bytes(new)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('path', nargs='?', type=Path, default=ROOT/'data/matrices.csv')
    args = parser.parse_args()
    add_metadata(args.path, ROOT/'data/task_metadata.csv')
