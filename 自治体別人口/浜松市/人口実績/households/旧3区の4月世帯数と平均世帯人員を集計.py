"""旧北区・旧浜北区・旧中区の4月世帯数を町字明細から集計する。"""
import argparse
import csv
import re
import runpy
from collections import defaultdict
from datetime import date
from pathlib import Path

import duckdb
from openpyxl.utils.cell import get_column_letter

shared = runpy.run_path(str(Path(__file__).with_name("三地区の4月世帯数と平均世帯人員を集計.py")))
ROOT = shared["ROOT"]
DISTRICTS = {
    "旧北区": "三ヶ日 引佐 細江 都田 新都田 三方原".split(),
    "旧浜北区": "麁玉 浜名 赤佐 北浜 中瀬".split(),
    "旧中区": "中央 アクト 西 県居 城北 駅南 江西 北 江東 萩丘 曳馬 富塚 佐鳴台 花川".split(),
}
YEARS = range(2006, 2027)
PARTIAL_YEARS = (2006, 2024)
SEPARATE_TOWNS = ("瓜内町", "法枝町")
TOTAL_LABELS = {"小計", "計", "総計", "住民登録計", "住民登録合計", "日本人住民", "外国人住民", "外国人"}


def normalized(value):
    text = shared["normalize"](value).replace("旅篭町", "旅籠町")
    return re.sub(r"([1-9])丁目", lambda m: "一二三四五六七八九"[int(m[1]) - 1] + "丁目", text)


def sum_values(values):
    return tuple(map(sum, zip(*values, strict=True)))


def source_rows(table):
    for col in (2, 8):
        for row, cells in enumerate(table, 1):
            if len(cells) < col + 4 or not isinstance(cells[col - 1], str):
                continue
            label = normalized(cells[col - 1])
            if not label:
                continue
            try:
                values = tuple(shared["count"](v) for v in cells[col:col + 4])
            except ValueError:
                continue
            yield col, row, label, values


def cells_at(col, row):
    return f"{get_column_letter(col)}{row}:{get_column_letter(col + 4)}{row}"


def load_age_export(export):
    folders = {d.name.split("_", 1)[-1]: d for d in (export / "地区").iterdir() if d.is_dir()}
    reference = defaultdict(dict)
    for district in (d for group in DISTRICTS.values() for d in group):
        folder = folders[district + "地区"]
        path = folder / "csv" / f"{folder.name}_03_population_indicators.csv"
        for row in shared["csv_rows"](path):
            y, m = row["yyyy_mm"].split("-")
            if m != "04" or int(y) not in YEARS:
                continue
            if row["area_role"] == "district_total":
                key = "total"
                value = shared["count"](row["total_population"])
            elif row["area_role"] == "member_area":
                key = normalized(row["area_name_canonical"])
                value = row["total_population"]  # 秘匿・合算表示があるので地区計で比較する。
            else:
                continue
            district_year = reference[int(y), district]
            if key in district_year:
                raise ValueError(f"年齢別人口の町字名が重複 {y} {district} {key}")
            district_year[key] = value
    return reference


def source_sheet(year, ward, district):
    if year == 2006:
        return "Sheet1"
    if year <= 2023:
        return ward.removeprefix("旧")
    if ward == "旧中区" or district == "三方原":
        return "中央区"
    return "浜名区"


def town_keys(year, district, age_towns):
    keys = {}
    for name in age_towns:
        raw = name
        if district == "江西" and name in ("中区瓜内町", "中区法枝町"):
            raw = name.removeprefix("中区")
        keys[raw] = name
    if district == "江西" and year >= 2025:
        # 世帯原本には旧中区分が別掲。年齢別人口表では旧南区分との合算。
        keys.update({"瓜内町※1": "旧中区瓜内町", "法枝町※2": "旧中区法枝町"})
    if district == "萩丘" and year <= 2016:
        keys.update({"高丘町無番地": "高丘町", "高丘町(無番地)": "高丘町"})
    return keys


def extract_district(year, district, sheet, rows, reference):
    age_towns = {name: value for name, value in reference.items() if name != "total"}
    keys = town_keys(year, district, age_towns)
    details = [row for row in rows if row[2] in keys]
    context = f"{year} {sheet} {district}"
    if len({row[2] for row in details}) != len(details):
        raise ValueError(f"原本の町字が重複 {context}")
    covered = {keys[row[2]] for row in details}
    if not age_towns.keys() <= covered:
        raise ValueError(f"原本に見つからない町字 {context} {sorted(age_towns.keys() - covered)}")
    if district == "江西" and year >= 2025 and not {"旧中区瓜内町", "旧中区法枝町"} <= covered:
        raise ValueError(f"旧中区分の別掲2町が見つかりません {context}")
    if district == "萩丘" and year <= 2016:
        annex = [row for row in details if "無番地" in row[2]]
        if len(annex) != 1:
            raise ValueError(f"高丘町の別掲行を特定できません {context}")
    else:
        annex = []
    for col, row, name, (_, male, female, total) in details:
        if male + female != total:
            raise ValueError(f"町字の男女計が不一致 {context} {cells_at(col, row)} {name}")

    values = sum_values(row[3] for row in details)
    regular = sum_values(row[3] for row in details if row not in annex)
    candidates = [
        (col, row, label) for col, row, label, nums in rows
        if label in {"小計", "住民登録計"} and nums == regular
        and any(c == col and r < row for c, r, name, nums in details if (c, r, name, nums) not in annex)
    ]
    if len(candidates) != 1:
        raise ValueError(f"明細と一致する地区小計を一意に特定できません {context} {candidates} {regular}")
    col, row, label = candidates[0]
    extra = [d for d in details if d[2] in ("瓜内町※1", "法枝町※2")]
    reference_extra = sum(d[3][3] for d in extra)
    delta = values[3] - reference_extra - reference["total"]
    return values, details, (cells_at(col, row), label, reference["total"], reference_extra, delta)


def collect(snapshot, export):
    dates = {shared["series_source_date"](year) for year in YEARS}
    books = shared["indexed_books"](snapshot, dates)
    age = load_age_export(export)
    ward_results, district_results, town_results = [], [], []
    for day in sorted(dates):
        year = day.year
        path, url, digest = books[year, day.month]
        active = [
            (ward, d, source_sheet(year, ward, d))
            for ward, districts in DISTRICTS.items() for d in districts
            if d != "花川" or year < 2020
        ]
        grids = {
            sheet: list(source_rows(table)) for sheet, table in shared["read_sheets"](
                path, {sheet for _, _, sheet in active}
            ).items()
        }
        totals = defaultdict(list)
        age_totals = defaultdict(int)
        seen_cells = set()
        for ward, district, sheet in active:
            values, details, audit = extract_district(year, district, sheet, grids[sheet], age[year, district])
            subtotal_cell, label, age_total, extra, delta = audit
            totals[ward].append(values)
            age_totals[ward] += age_total
            district_results.append((year, day, ward, district + "地区", sheet, subtotal_cell, label,
                                     *values, len(details), age_total, extra, delta))
            for col, row, name, town_values in details:
                cell = cells_at(col, row)
                if (sheet, cell) in seen_cells:
                    raise ValueError(f"同じ原本行を二重計上 {year} {sheet} {cell}")
                seen_cells.add((sheet, cell))
                town_results.append((year, ward, district + "地区", sheet, cell, name, *town_values))

        for ward, subtotals in totals.items():
            values = sum_values(subtotals)
            status = "参考値（瓜内町・法枝町の旧中区分を除く）" if ward == "旧中区" and year in PARTIAL_YEARS else "旧区域"
            ward_cell = ""
            if 2007 <= year <= 2023:
                label = "住民登録合計" if year <= 2012 else "総計"
                candidates = [
                    (cells_at(c, r), v) for c, r, name, v in grids[ward.removeprefix("旧")] if name == label
                ]
                if len(candidates) != 1 or candidates[0][1] != values:
                    raise ValueError(f"地区合計と公表区計が不一致 {year} {ward} {values} {candidates}")
                ward_cell = candidates[0][0]
            ward_results.append((
                year, day, ward, status, "日本人住民" if year <= 2012 else "日本人・外国人住民",
                *values, age_totals[ward], ward_cell, shared["relative_path"](path), url, digest,
            ))
    return ward_results, district_results, town_results


def write_results(out, result):
    out.mkdir(parents=True, exist_ok=False)
    with duckdb.connect(str(out / "旧3区の4月世帯数.duckdb")) as db:
        schemas = [
            ("ward_april", "year INTEGER, source_date DATE, ward VARCHAR, area_status VARCHAR, population_scope VARCHAR, "
             "households INTEGER, male INTEGER, female INTEGER, population INTEGER, age_population INTEGER, "
             "published_ward_total_cells VARCHAR, source_file VARCHAR, source_url VARCHAR, source_sha256 VARCHAR"),
            ("district_audit", "year INTEGER, source_date DATE, ward VARCHAR, district VARCHAR, source_sheet VARCHAR, "
             "subtotal_cells VARCHAR, subtotal_label VARCHAR, households INTEGER, male INTEGER, female INTEGER, "
             "population INTEGER, town_rows INTEGER, age_population INTEGER, restored_town_population INTEGER, "
             "population_delta_same_scope INTEGER"),
            ("town_detail", "year INTEGER, ward VARCHAR, district VARCHAR, source_sheet VARCHAR, source_cells VARCHAR, "
             "source_town_name VARCHAR, households INTEGER, male INTEGER, female INTEGER, population INTEGER"),
        ]
        for (table, schema), rows in zip(schemas, result, strict=True):
            db.execute(f"CREATE TABLE {table} ({schema})")
            parameters = ", ".join("?" for _ in rows[0])
            db.executemany(f"INSERT INTO {table} VALUES ({parameters})", rows)
        db.execute("""
            CREATE VIEW ward_indicators AS
            SELECT *, population::DOUBLE / households AS average_household_size,
                100.0 * male / population AS male_pct, 100.0 * female / population AS female_pct
            FROM ward_april
        """)
        files = [
            ("旧3区の世帯数・人口・平均世帯人員.csv", """
                SELECT year AS 年, source_date AS 世帯表基準日, ward AS 旧区, area_status AS 区域の扱い,
                    population_scope AS 集計対象, households AS 世帯数, male AS 男性人口, female AS 女性人口,
                    population AS 総人口, round(average_household_size, 3) AS 平均世帯人員,
                    round(male_pct, 2) AS "男性割合（％）", round(female_pct, 2) AS "女性割合（％）",
                    age_population AS 年齢別人口の地区計合計, published_ward_total_cells AS 公表区計の原本セル,
                    source_file AS 原本パス, source_url AS 原本URL, source_sha256 AS 原本SHA256
                FROM ward_indicators ORDER BY year, CASE ward WHEN '旧北区' THEN 1 WHEN '旧浜北区' THEN 2 ELSE 3 END
            """),
            ("地区別の明細・小計照合.csv", """
                SELECT year AS 年, ward AS 旧区, district AS 地区, source_sheet AS 原本シート,
                    subtotal_cells AS 小計セル, subtotal_label AS 小計見出し, town_rows AS 町字明細行数,
                    households AS 世帯数, male AS 男性人口, female AS 女性人口, population AS 総人口,
                    age_population AS 年齢別人口の地区計, restored_town_population AS 年齢別人口に別掲されない旧中区2町の人口,
                    population_delta_same_scope AS "人口差（同じ範囲で比較）"
                FROM district_audit ORDER BY year, ward, district
            """),
            ("町字別の世帯数明細.csv", """
                SELECT year AS 年, ward AS 旧区, district AS 地区, source_town_name AS 町字,
                       households AS 世帯数, population AS 総人口, source_sheet AS 原本シート, source_cells AS 原本セル
                FROM town_detail ORDER BY year, ward, district, source_cells
            """),
        ]
        for filename, query in files:
            cursor = db.execute(query)
            shared["write_csv"](out / filename, [col[0] for col in cursor.description], cursor.fetchall())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--snapshot", type=Path, default=shared["SNAPSHOT"])
    parser.add_argument("--age-export", type=Path, default=shared["AGE_EXPORT"])
    parser.add_argument("--out-dir", type=Path)
    args = parser.parse_args()
    result = collect(args.snapshot.resolve(), args.age_export.resolve())
    wards, districts, towns = result
    if len({(row[0], row[2]) for row in wards}) != len(YEARS) * len(DISTRICTS):
        raise ValueError("旧区の年次集計に欠落があります")
    print(f"旧区年 {len(wards)}、地区年 {len(districts)}、町字明細 {len(towns)}")
    for row in districts:
        if row[-1] != 0:
            print("同じ範囲での年齢別人口差", row)
    for row in wards:
        if row[0] in (2006, 2024, 2025, 2026):
            print(*row[:10])
    if args.out_dir:
        write_results(args.out_dir.resolve(), result)


if __name__ == "__main__":
    main()
