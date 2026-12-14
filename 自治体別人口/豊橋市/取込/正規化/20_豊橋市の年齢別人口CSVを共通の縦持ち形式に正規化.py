"""Normalize archived Toyohashi citywide age-by-sex CSVs."""
import csv
from datetime import date, datetime
from hashlib import file_digest
from io import StringIO
import json
import os
from pathlib import Path
import re
import unicodedata

COLUMNS = (
    "yyyy_mm", "date", "area_name", "area_level", "district_name", "sex",
    "age_min", "age_max", "age_label", "population", "population_status",
    "source_file", "source_row", "source_col",
)
SEXES = {"male": ("総人口男",), "female": ("総人口女",), "total": ("総人口計", "総人口")}
AGE = re.compile(r"(\d+)(?:歳)?(?:[~〜‐–-](\d+))?歳?(以上)?")


def token(text):
    return re.sub(r"\s+", "", unicodedata.normalize("NFKC", text))


def decode_csv(path):
    data = path.read_bytes()
    for encoding in ("utf-8-sig", "cp932"):
        try:
            return data.decode(encoding)
        except UnicodeDecodeError:
            continue
    raise ValueError(f"unsupported CSV encoding: {path}")


def normalize_file(path, entry):
    reader = csv.reader(StringIO(decode_csv(path), newline=""))
    header = [re.sub(r"(?:\[人\]|〔人〕|\(人\))$", "", token(field)) for field in next(reader)]
    if header[0] != "年齢":
        raise ValueError(f"missing age header: {path}")
    columns = {}
    for sex, aliases in SEXES.items():
        matches = [index for index, field in enumerate(header) if field in aliases]
        if len(matches) != 1:
            raise ValueError(f"expected a unique {sex} population column: {path}")
        columns[sex] = matches[0]

    day = date.fromisoformat(entry["reference_date"])
    published_totals = None
    sums = dict.fromkeys(SEXES, 0)
    rows = []
    sex_sum_mismatches = 0
    for values in reader:
        if not any(value.strip() for value in values):
            continue
        label = values[0].strip()
        age_text = token(label)
        if age_text == "平均年齢":
            continue
        area_counts = {}
        for sex, index in columns.items():
            cleaned = token(values[index]).replace(",", "") if len(values) > index else ""
            if not re.fullmatch(r"[0-9]+", cleaned):
                raise ValueError(f"invalid population at {path}:{reader.line_num} ({sex})")
            area_counts[sex] = int(cleaned)
        if age_text == "合計":
            if published_totals is not None:
                raise ValueError(f"duplicate total row at {path}:{reader.line_num}")
            published_totals = area_counts
            continue
        match = AGE.fullmatch(age_text)
        if not match:
            raise ValueError(f"unsupported age label at {path}:{reader.line_num}: {label}")
        lower = int(match[1])
        upper = None if match[3] else int(match[2] or match[1])
        if match[2] and (match[3] or upper < lower):
            raise ValueError(f"invalid age range at {path}:{reader.line_num}")
        sex_sum_mismatches += area_counts["male"] + area_counts["female"] != area_counts["total"]
        for sex, value in area_counts.items():
            sums[sex] += value
            rows.append((
                day.isoformat()[:7], day.isoformat(), "豊橋市", "city", "", sex,
                lower, upper, label, value, "published",
                f"{entry['month']}/{path.name}", reader.line_num, columns[sex] + 1,
            ))
    if not rows or published_totals is None:
        raise ValueError(f"age rows and published totals are required: {path}")
    return rows, {
        "reference_date": day.isoformat(), "file": f"{entry['month']}/{path.name}",
        "age_rows": len(rows) // len(SEXES), "sex_sum_mismatches": sex_sum_mismatches,
        "male_minus_control": sums["male"] - published_totals["male"],
        "female_minus_control": sums["female"] - published_totals["female"],
        "total_minus_control": sums["total"] - published_totals["total"],
    }


def find_snapshot(archive_root):
    if not archive_root.is_dir():
        raise ValueError(f"archive does not exist: {archive_root}")
    runs = [
        path for path in archive_root.iterdir()
        if (path / "_manifest_download.csv").is_file()
        and any((path / name).is_file() for name in ("_SUCCESS.txt", "_WARN.txt"))
    ]
    if not runs:
        raise ValueError(f"no completed snapshot: {archive_root}")
    return max(runs, key=lambda path: path.name)


def main():
    request = json.loads(os.environ["POPULATION_PIPELINE_REQUEST"])
    workspace = Path(request["workspace"])
    selected = request["inputs"].get("00")
    snapshot = Path(selected) if selected else find_snapshot(workspace / "data" / "archive")
    manifest = snapshot / "_manifest_download.csv"
    with manifest.open(encoding="utf-8-sig", newline="") as stream:
        entries = sorted(
            (row for row in csv.DictReader(stream) if row["status"] == "downloaded"),
            key=lambda row: row["reference_date"],
        )
    if not entries:
        raise ValueError(f"no downloaded records in {manifest}")
    seen = set()
    all_rows = []
    audits = []
    for entry in entries:
        month, name, day = entry["month"], entry["filename_saved"], entry["reference_date"]
        if month not in ("04", "10") or day[5:7] != month or Path(name).name != name or day in seen:
            raise ValueError(f"invalid month, filename or duplicate date in {manifest}: {day}, {name}")
        seen.add(day)
        source = snapshot / month / name
        with source.open("rb") as stream:
            if file_digest(stream, "sha256").hexdigest() != entry["sha256"].lower():
                raise ValueError(f"snapshot hash mismatch: {source}")
        rows, audit = normalize_file(source, entry)
        all_rows.extend(rows)
        audits.append(audit)

    run_id = f"{datetime.now():%Y%m%d_%H%M%S}_{os.getpid()}"
    output = workspace / "data" / "normalized" / "20_population_long" / run_id
    output.mkdir(parents=True)
    with (output / "population_normalized.csv").open("w", encoding="utf-8", newline="") as stream:
        writer = csv.writer(stream)
        writer.writerow(COLUMNS)
        writer.writerows(all_rows)
    with (output / "source_audit.csv").open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=audits[0])
        writer.writeheader()
        writer.writerows(audits)
    metadata = {"snapshot": str(snapshot), "manifest": str(manifest), "files": len(audits), "rows": len(all_rows)}
    (output / "process_manifest.json").write_text(json.dumps(metadata, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    print(f"Normalized: {output} ({len(audits)} CSVs, {len(all_rows)} rows)")


if __name__ == "__main__":
    main()
