"""浜松市の三ヶ日・引佐・細江について、確認済みの原本セルから各年4月の世帯統計を作る。"""

from __future__ import annotations

import argparse
import csv
import hashlib
import re
import unicodedata
from collections import defaultdict
from dataclasses import dataclass
from datetime import date, datetime, timedelta, timezone
from pathlib import Path
from tempfile import TemporaryDirectory

import duckdb
import xlrd
from openpyxl import load_workbook
from openpyxl.utils.cell import column_index_from_string, get_column_letter


ROOT = Path(__file__).resolve().parents[4]
LAYOUT = Path(__file__).with_name("三地区の世帯数原本セル対応表.csv")
SNAPSHOT = (
    ROOT / "data/浜松市/区別・町字別世帯数人口/archive/snapshots/2026-04-27T134129+0900"
)
AGE_EXPORT = (
    ROOT / "浜松市/町字別・年齢別人口表/data/exports/41_area_csv_rds/20260621_071627"
)
OUTPUT_ROOT = ROOT / "data/exports/hamamatsu_household_size_april"
DISTRICTS = ("三ヶ日地区", "引佐地区", "細江地区")
YEARS = range(2006, 2027)
COUNTS = ("世帯数", "男", "女", "計")


@dataclass(frozen=True)
class Layout:
    source_date: date
    district: str
    sheet: str
    town_col: int
    header: int
    first: int
    last: int
    subtotal: int
    total_label: str


def normalize(value):
    if value is None:
        return ""
    text = unicodedata.normalize("NFKC", str(value))
    return re.sub(r"\s+", "", text).replace("ヶ", "ケ").replace("ヵ", "ケ")


def csv_rows(path):
    with path.open(encoding="utf-8-sig", newline="") as file:
        yield from csv.DictReader(file)


def sha256(path):
    with path.open("rb") as file:
        return hashlib.file_digest(file, "sha256").hexdigest()


def relative_path(path):
    return path.relative_to(ROOT).as_posix() if path.is_relative_to(ROOT) else path.as_posix()


def series_source_date(year):
    # 2008年10月から、市は同じ境界の表示を「月末」から「翌月1日」に変更した。
    return date(year, 3, 31) if year <= 2008 else date(year, 4, 1)


def load_layout(path):
    by_date = defaultdict(list)
    keys = set()
    for row in csv_rows(path):
        item = Layout(
            date.fromisoformat(row["source_date"]), row["district"], row["sheet"],
            column_index_from_string(row["town_column"]), int(row["header_row"]),
            int(row["first_town_row"]), int(row["last_town_row"]), int(row["subtotal_row"]),
            row["subtotal_label"],
        )
        key = (item.source_date, item.district)
        if key in keys:
            raise ValueError(f"対応表の地区と基準日が重複しています {key}")
        keys.add(key)
        by_date[item.source_date].append(item)

    expected_dates = {series_source_date(year) for year in YEARS}
    expected_dates.update(date(year, 4, 30) for year in (2006, 2007, 2008))
    expected_keys = {(day, district) for day in expected_dates for district in DISTRICTS}
    if keys != expected_keys:
        raise ValueError(f"対応表の差分　不足 {sorted(expected_keys - keys)}　余分 {sorted(keys - expected_keys)}")
    return by_date


def indexed_books(snapshot, dates):
    required = {(day.year, day.month) for day in dates}
    books = {}
    for row in csv_rows(snapshot / "_manifest_download.csv"):
        if not row["year"].isdigit() or not row["month"].isdigit():
            continue
        key = (int(row["year"]), int(row["month"]))
        if key not in required or row["status"] != "downloaded":
            continue
        if key in books:
            raise ValueError(f"取得記録に同じ年月の原本が複数あります {key}")
        path = snapshot / row["bucket"] / row["year"] / row["filename_saved"]
        if sha256(path) != row["sha256"]:
            raise ValueError(f"原本のSHA-256が取得記録と異なります {path}")
        books[key] = (path, row["url"], row["sha256"])
    if books.keys() != required:
        raise ValueError(f"取得記録にない年月 {sorted(required - books.keys())}")
    return books


def read_sheets(path, names):
    if path.suffix.lower() == ".xls":
        book = xlrd.open_workbook(path, on_demand=True)
        try:
            tables = {}
            for name in names:
                sheet = book.sheet_by_name(name)
                # エラーセルの内部コードは人数として扱わない。
                tables[name] = [
                    tuple(xlrd.error_text_from_code[cell.value] if cell.ctype == xlrd.XL_CELL_ERROR
                          else cell.value for cell in sheet.row(i))
                    for i in range(sheet.nrows)
                ]
            return tables
        finally:
            book.release_resources()
    if path.suffix.lower() == ".xlsx":
        book = load_workbook(path, data_only=True, read_only=True)
        try:
            return {name: list(book[name].values) for name in names}
        finally:
            book.close()
    raise ValueError(f"未対応のExcel形式 {path}")


def count(value):
    if isinstance(value, (int, float)) and not isinstance(value, bool):
        if value >= 0 and value % 1 == 0:
            return int(value)
    if isinstance(value, str):
        value = unicodedata.normalize("NFKC", value).strip()
        if re.fullmatch(r"[0-9]+|[0-9]{1,3}(,[0-9]{3})+", value):
            return int(value.replace(",", ""))
    raise ValueError(f"非負整数の人数・世帯数ではありません {value!r}")


def age_references(export):
    references = {}
    for number, district in enumerate(DISTRICTS, 1):
        prefix = f"{number:02d}_{district}"
        path = export / "地区" / prefix / "csv" / f"{prefix}_03_population_indicators.csv"
        totals = {}
        towns = defaultdict(dict)
        for row in csv_rows(path):
            period = row["yyyy_mm"]
            if not period.endswith("-04") or int(period[:4]) not in YEARS:
                continue
            year = int(period[:4])
            if row["export_district_name"] != district:
                raise ValueError(f"年齢別人口の地区名が異なります {path} {period}")
            if row["area_role"] == "district_total":
                if year in totals or row["area_level"] != "district":
                    raise ValueError(f"年齢別人口の地区計が一意に取れません {path} {period}")
                totals[year] = count(row["total_population"])
            elif row["area_role"] == "member_area":
                name = normalize(row["area_name_canonical"])
                if not name or name in towns[year]:
                    raise ValueError(f"年齢別人口の町字名が空欄か重複しています {path} {period} {name}")
                towns[year][name] = count(row["total_population"])
        if set(totals) != set(YEARS):
            raise ValueError(f"年齢別人口の地区計がない年 {path} {sorted(set(YEARS) - totals.keys())}")
        reference_path = relative_path(path)
        reference_sha = sha256(path)
        for year, population in totals.items():
            references[year, district] = (population, towns[year], reference_path, reference_sha)
    return references


def extract(item, rows, book, reference):
    path, url, digest = book
    source_date, district = item.source_date, item.district
    column = item.town_col
    addr = get_column_letter
    year = source_date.year
    context = f"{path.name} / {item.sheet} / {district}"

    def at(row, col):
        if 1 <= row <= len(rows) and 1 <= col <= len(rows[row - 1]):
            return rows[row - 1][col - 1]
        return None

    def values(row):
        try:
            return tuple(count(at(row, col)) for col in range(column + 1, column + 5))
        except ValueError as error:
            raise ValueError(f"{context} {addr(column + 1)}{row}:{addr(column + 4)}{row} {error}") from error

    if column < 2 or not 1 <= item.header < item.first <= item.last < item.subtotal <= len(rows):
        raise ValueError(f"指定セルの範囲が不正です {context} {item}")
    headers = tuple(normalize(at(item.header, col)) for col in range(column + 1, column + 5))
    if headers != COUNTS or normalize(at(item.header, column)) not in ("町名", "町字名"):
        raise ValueError(f"町字名・世帯数・男女・計の見出しを確認できません {context} {headers}")
    label = at(item.subtotal, column)
    if normalize(label) != item.total_label:
        raise ValueError(f"小計の表記が対応表と異なります {context} {addr(column)}{item.subtotal} {label!r}")

    # 地区名の文字は町字名の左で縦に分かれる。町数や注記のセルは文字列に加えない。
    area_column = [(row, at(row, column - 1)) for row in range(item.first, item.subtotal + 1)]
    area_name = normalize(district)
    fragments = [normalize(value) for _, value in area_column]
    if "".join(value for value in fragments if len(value) == 1 and value in area_name) != area_name:
        raise ValueError(f"縦書きの地区名が対応表と異なります {context} {fragments}")
    count_cells = [(row, value) for row, value in area_column if isinstance(value, (int, float))]
    if len(count_cells) != 1:
        raise ValueError(f"原本の町数欄を一意に特定できません {context} {count_cells}")
    count_row, printed_count = count_cells[0]

    for row in range(item.last + 1, item.subtotal):
        if any(normalize(at(row, col)) for col in range(column, column + 5)):
            raise ValueError(f"町字明細の末尾と小計の間に値があります {context} {addr(column)}{row}")

    includes_jinguji = district == "引佐地区" and year >= 2013
    prefix = normalize(district.removesuffix("地区") + "町")
    age_population, age_towns, age_path, age_sha = reference
    names = set()
    towns = []
    for row in range(item.first, item.last + 1):
        official_name = at(row, column)
        name = normalize(official_name)
        if not ((name.startswith(prefix) and name != prefix) or (includes_jinguji and name == "神宮寺町")):
            raise ValueError(f"地区内で想定していない町字名です {context} {addr(column)}{row} {official_name!r}")
        if name in names:
            raise ValueError(f"小計前の町字名が重複しています {context} {official_name}")
        names.add(name)
        towns.append((
            source_date, district, row, f"{addr(column)}{row}:{addr(column + 4)}{row}",
            official_name, *values(row), age_towns.get(name),
        ))
    if includes_jinguji and "神宮寺町" not in names:
        raise ValueError(f"2013年以降の引佐地区に神宮寺町の明細がありません {context}")

    households, male, female, population = values(item.subtotal)
    if households == 0 or population == 0:
        raise ValueError(f"地区の世帯数または総人口がゼロです {context}")
    scope = "日本人住民" if year <= 2012 else "日本人・外国人住民"
    subtotal = (
        source_date, district, DISTRICTS.index(district) + 1, date(year, 4, 1),
        source_date == series_source_date(year), scope, households, male, female, population,
        relative_path(path), item.sheet, url, digest,
        f"{addr(column)}{item.header}:{addr(column + 4)}{item.header}",
        f"{addr(column)}{item.first}:{addr(column + 4)}{item.last}",
        f"{addr(column)}{item.subtotal}:{addr(column + 4)}{item.subtotal}",
        label, f"{addr(column - 1)}{count_row}", count(printed_count),
        age_path, age_sha, age_population, len(age_towns.keys() - names),
    )
    return subtotal, towns


def load_inputs(snapshot, export, layout_path):
    layout = load_layout(layout_path)
    books = indexed_books(snapshot, layout)
    age = age_references(export)
    subtotals, towns = [], []
    for day, items in sorted(layout.items()):
        book = books[day.year, day.month]
        sheets = read_sheets(book[0], {item.sheet for item in items})
        for item in items:
            subtotal, details = extract(item, sheets[item.sheet], book, age[day.year, item.district])
            subtotals.append(subtotal)
            towns.extend(details)
    return subtotals, towns


def build_database(db, subtotals, towns):
    db.execute("""
        CREATE TABLE source_subtotals (
            source_date DATE, district VARCHAR, district_order INTEGER, april_date DATE,
            used_in_series BOOLEAN, population_scope VARCHAR,
            households INTEGER, male INTEGER, female INTEGER, population INTEGER,
            source_file VARCHAR, source_sheet VARCHAR, source_url VARCHAR, source_sha256 VARCHAR,
            header_cells VARCHAR, town_cells VARCHAR, subtotal_cells VARCHAR, subtotal_label VARCHAR,
            printed_town_count_cell VARCHAR, printed_town_count INTEGER,
            age_reference_file VARCHAR, age_reference_sha256 VARCHAR, age_population INTEGER,
            age_only_towns INTEGER,
            PRIMARY KEY (source_date, district)
        )
    """)
    db.execute("""
        CREATE TABLE town_detail (
            source_date DATE, district VARCHAR, excel_row INTEGER, source_cells VARCHAR,
            town_name VARCHAR, households INTEGER, male INTEGER, female INTEGER, population INTEGER,
            age_population INTEGER,
            PRIMARY KEY (source_date, district, excel_row),
            FOREIGN KEY (source_date, district) REFERENCES source_subtotals (source_date, district)
        )
    """)
    db.executemany("INSERT INTO source_subtotals VALUES (" + ", ".join(["?"] * len(subtotals[0])) + ")", subtotals)
    db.executemany("INSERT INTO town_detail VALUES (" + ", ".join(["?"] * len(towns[0])) + ")", towns)
    db.execute("""
        CREATE VIEW reconciliation AS
        WITH detail AS (
            SELECT source_date, district, count(*) AS detail_rows,
                sum(households) AS detail_households, sum(male) AS detail_male,
                sum(female) AS detail_female, sum(population) AS detail_population,
                count(*) FILTER (WHERE male + female <> population) AS town_sex_total_errors,
                count(*) FILTER (WHERE population IS DISTINCT FROM age_population) AS town_age_differences
            FROM town_detail
            GROUP BY source_date, district
        )
        SELECT s.*, d.detail_rows, d.detail_households, d.detail_male, d.detail_female, d.detail_population,
            s.households - d.detail_households AS households_delta,
            s.male - d.detail_male AS male_delta,
            s.female - d.detail_female AS female_delta,
            s.population - d.detail_population AS population_delta,
            s.male + s.female - s.population AS sex_total_delta,
            d.town_sex_total_errors,
            d.detail_rows - s.printed_town_count AS printed_count_delta,
            s.population - s.age_population AS population_minus_age,
            d.town_age_differences + s.age_only_towns AS town_population_differences,
            CASE
                WHEN NOT s.used_in_series THEN '基準日違い（参考）'
                WHEN s.population = s.age_population THEN '一致'
                ELSE '不一致'
            END AS age_population_check
        FROM source_subtotals s
        JOIN detail d USING (source_date, district)
    """)
    db.execute("""
        CREATE VIEW district_april AS
        SELECT april_date, district, district_order, source_date, population_scope,
            households, male, female, population, population::DOUBLE / households AS average_household_size,
            100.0 * male / population AS male_pct, 100.0 * female / population AS female_pct
        FROM source_subtotals
        WHERE used_in_series
    """)


def verify_database(db):
    inconsistent = db.execute("""
        SELECT source_date, district, source_sheet, subtotal_cells, households_delta,
            male_delta, female_delta, population_delta, sex_total_delta, town_sex_total_errors
        FROM reconciliation
        WHERE households_delta <> 0 OR male_delta <> 0 OR female_delta <> 0 OR population_delta <> 0
            OR sex_total_delta <> 0 OR town_sex_total_errors <> 0
    """).fetchall()
    if inconsistent:
        raise ValueError(f"原本の小計と町字明細または男女計に差があります {inconsistent}")

    adopted, age_matches, town_mismatches, references = db.execute("""
        SELECT count(*) FILTER (WHERE used_in_series) AS district_years,
            count(*) FILTER (WHERE used_in_series AND age_population_check = '一致') AS age_matches,
            count(*) FILTER (WHERE used_in_series AND town_population_differences <> 0) AS age_town_mismatches,
            count(*) FILTER (WHERE NOT used_in_series) AS april_end_audit_rows
        FROM reconciliation
    """).fetchone()
    print(f"採用 {adopted}件、地区人口の一致 {age_matches}件、"
          f"町字人口に差がある地区年 {town_mismatches}件、4月末の参考行 {references}件")
    for row in db.execute("""
        SELECT source_date, district, printed_town_count_cell, printed_town_count, detail_rows
        FROM reconciliation WHERE printed_count_delta <> 0
        ORDER BY source_date, district_order
    """).fetchall():
        print("町数表記と明細行数に差があります", *row)
    for row in db.execute("""
        SELECT source_date, district, population, age_population, population_minus_age, town_population_differences
        FROM reconciliation
        WHERE used_in_series AND (age_population_check <> '一致' OR town_population_differences <> 0)
        ORDER BY source_date, district_order
    """).fetchall():
        print("年齢別人口と差があります", *row)


def write_csv(path, header, records):
    # UTF-8 BOMで日本語の見出しをExcelから開けるようにする。
    with path.open("w", encoding="utf-8-sig", newline="") as file:
        writer = csv.writer(file)
        writer.writerow(header)
        writer.writerows(records)


def write_reports(db, destination, font):
    series = db.execute("""
        SELECT april_date, district, source_date, population_scope, households, male, female, population,
            round(average_household_size, 3), round(male_pct, 2), round(female_pct, 2)
        FROM district_april ORDER BY april_date, district_order
    """).fetchall()
    write_csv(
        destination / "地区別の世帯数・人口・平均世帯人員.csv",
        ("比較対象日", "地区", "世帯表の基準日", "集計対象", "世帯数", "男性人口", "女性人口", "総人口",
         "平均世帯人員（人／世帯）", "男性割合（％）", "女性割合（％）"),
        series,
    )
    by_date = {(row[0], row[1]): row for row in series}
    write_csv(
        destination / "平均世帯人員の年次一覧.csv",
        ("比較対象日", "世帯表の基準日", "集計対象", *(f"{district}（人／世帯）" for district in DISTRICTS)),
        (
            (day, by_date[day, DISTRICTS[0]][2], by_date[day, DISTRICTS[0]][3],
             *(f"{by_date[day, district][8]:.3f}" for district in DISTRICTS))
            for day in sorted({row[0] for row in series})
        ),
    )

    audit = db.execute("""
        SELECT april_date, source_date, district, CASE WHEN used_in_series THEN '採用' ELSE '参考' END,
            households, detail_households, households_delta,
            male, detail_male, male_delta, female, detail_female, female_delta,
            population, detail_population, population_delta, sex_total_delta, town_sex_total_errors,
            printed_town_count, detail_rows, printed_count_delta, printed_town_count_cell,
            age_population, population_minus_age, age_population_check, town_population_differences,
            source_file, source_sheet, header_cells, town_cells, subtotal_cells, subtotal_label,
            source_url, source_sha256, age_reference_file, age_reference_sha256
        FROM reconciliation ORDER BY april_date, used_in_series DESC, district_order
    """).fetchall()
    write_csv(
        destination / "原本と年齢別人口の照合.csv",
        ("比較対象日", "世帯表の基準日", "地区", "採用区分", "小計世帯数", "明細世帯数合計", "世帯数差（小計－明細）",
         "小計男性", "明細男性合計", "男性差", "小計女性", "明細女性合計", "女性差", "小計人口",
         "明細人口合計", "人口差（小計－明細）", "男女計差（男＋女－計）", "男女計が不一致の町字行数",
         "原本の町数表記", "町字明細行数", "町数差（明細－表記）", "町数表記セル",
         "年齢別人口表の地区計", "人口差（世帯表－年齢別）", "人口照合結果", "年齢別人口表と差がある町字数",
         "原本パス", "シート名", "見出しセル", "明細セル", "小計セル", "小計の見出し",
         "原本URL", "原本SHA256", "年齢別人口CSV", "年齢別人口CSVSHA256"),
        audit,
    )
    points = db.execute("""
        SELECT year(april_date), district, average_household_size
        FROM district_april ORDER BY april_date, district_order
    """).fetchall()
    plot_household_size(points, destination, font)


def plot_household_size(points, destination, font_path):
    from matplotlib import font_manager, ticker
    from matplotlib.backends.backend_agg import FigureCanvasAgg
    from matplotlib.figure import Figure

    if font_path:
        font = font_manager.FontProperties(fname=font_path)
    else:
        windows_font = Path("C:/Windows/Fonts/meiryo.ttc")
        if windows_font.is_file():
            font = font_manager.FontProperties(fname=windows_font)
        else:
            font_name = font_manager.findfont("Noto Sans CJK JP", fallback_to_default=False)
            font = font_manager.FontProperties(fname=font_name)

    fig = Figure(figsize=(11, 5.6), facecolor="#FFFFFF")
    FigureCanvasAgg(fig)
    ax = fig.add_axes((0.10, 0.20, 0.84, 0.63))
    colors = ("#16736A", "#315A99", "#AA5327")
    markers = ("o", "s", "^")
    styles = ("-", "--", "-.")
    end_labels = []
    for district, color, marker, style in zip(DISTRICTS, colors, markers, styles):
        years, values = zip(*((year, value) for year, name, value in points if name == district))
        ax.plot(years, values, color=color, linestyle=style, marker=marker, linewidth=1.85,
                markersize=4.1, markeredgewidth=0, zorder=3)
        end_labels.append((values[-1], district, color))
    previous_y = 0
    for value, district, color in sorted(end_labels):
        label_y = max(value, previous_y + 0.095)
        previous_y = label_y
        ax.annotate(
            f"{district.removesuffix('地区')}  {value:.2f}", xy=(2026, value), xytext=(2026.38, label_y),
            va="center", fontsize=11, color=color, fontproperties=font,
            arrowprops={"arrowstyle": "-", "color": color, "lw": 0.9, "shrinkA": 4, "shrinkB": 4},
        )

    ax.set_xlim(2005.7, 2028.35)
    ax.set_ylim(2.10, 3.70)
    ax.set_xticks(list(range(2006, 2027, 2)))
    ax.yaxis.set_major_locator(ticker.MultipleLocator(0.25))
    ax.tick_params(axis="both", length=0, pad=8, colors="#425468", labelsize=10)
    ax.set_axisbelow(True)
    ax.grid(axis="y", color="#E5EBF0", linewidth=0.85)
    ax.axvline(2012 + 1 / 3, color="#A9B7C2", linestyle=(0, (2, 3)), linewidth=1.2, zorder=2)
    ax.text(2012.57, 3.58, "集計対象の変更", fontproperties=font, fontsize=9, color="#526477")
    for name in ("top", "right", "left"):
        ax.spines[name].set_visible(False)
    ax.spines["bottom"].set_color("#ABB9C6")

    fig.text(0.10, 0.93, "三ヶ日・引佐・細江の平均世帯人員", fontproperties=font,
             fontsize=22, color="#132D40")
    fig.text(0.10, 0.865, "2006〜2026年 各年4月1日時点相当（人／世帯）", fontproperties=font,
             fontsize=11.5, color="#425468")
    fig.text(0.10, 0.104, "2012年4月までは日本人住民。2013年4月からは外国人住民を含む。",
             fontproperties=font, fontsize=9.5, color="#425468")
    fig.text(0.10, 0.064, "2006〜2008年は3月末値。出典　浜松市「区別・町字別世帯数人口一覧表」",
             fontproperties=font, fontsize=9.5, color="#425468")
    fig.savefig(destination / "平均世帯人員の推移.png", dpi=180)
    fig.savefig(destination / "平均世帯人員の推移.svg")


def main(layout_path=LAYOUT):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--snapshot", type=Path, default=SNAPSHOT, help="世帯数原本のスナップショット")
    parser.add_argument("--age-export", type=Path, default=AGE_EXPORT, help="41工程の人口指標CSVの実行フォルダ")
    parser.add_argument("--out-dir", type=Path, help="出力先の新規ディレクトリ")
    parser.add_argument("--font", type=Path, help="作図に使う日本語フォントのパス")
    parser.add_argument("--check-only", action="store_true", help="原本の確認と照合まで行う")
    args = parser.parse_args()
    subtotals, towns = load_inputs(args.snapshot.resolve(), args.age_export.resolve(), layout_path)
    if args.check_only:
        with duckdb.connect() as db:
            build_database(db, subtotals, towns)
            verify_database(db)
        return

    run_id = datetime.now(timezone(timedelta(hours=9))).strftime("%Y%m%d_%H%M%S")
    output = (args.out_dir or OUTPUT_ROOT / run_id).resolve()
    if output.exists():
        raise FileExistsError(f"未作成の出力先を指定してください {output}")
    output.parent.mkdir(parents=True, exist_ok=True)
    with TemporaryDirectory(prefix=".households_", dir=output.parent) as temporary:
        stage = Path(temporary) / "result"
        stage.mkdir()
        with duckdb.connect(str(stage / "hamamatsu_household_size_april.duckdb")) as db:
            build_database(db, subtotals, towns)
            verify_database(db)
            write_reports(db, stage, args.font)
        stage.rename(output)
    print(f"出力先 {output}")


if __name__ == "__main__":
    main()
