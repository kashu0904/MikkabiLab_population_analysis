# -*- coding: utf-8 -*-
"""
豊橋市「年齢（各歳）男女別人口表」CSVダウンロード（研究用アーカイブ凍結版）

- 豊橋市公式ページ内の「年齢(各歳)男女別人口表(平成8年10月～)」→「CSV形式」の表だけを対象とする。
- 年月はCSVファイル名から推定せず、HTML表の「年の行」「4月/10月の列」から確定する。
- このスクリプトと同じフォルダ/data/archive/<timestamp>/ 以下へ保存する。
- CSV本体は 04/ と 10/ に分け、豊橋市が配布する元ファイル名のまま保存する。
- スナップショット内に以下を同梱する。
  - _manifest_download.csv（年月/URL/取得日時/ETag/Last-Modified/sha256 等）
  - _run_meta.json（実行メタ、スクリプトsha256、Python/依存など）
  - source_pages/（取得時点の入口ページHTML）
  - tools/（実行時点のスクリプトコピー、requirements.txt、run_command.txt）
  - _README.txt（運用ルール）

設計上の重要事項:
- ページ内の「年齢3区分男女別人口」「年齢（5歳階級）男女別人口」等のCSVは取得しない。
- 平成31年の行にある10月データも、行の西暦年=2019・列=10月として扱う。
- 4月/10月以外の月列が対象表に追加された場合は警告するが、自動取得対象にはしない。
- 対象表そのものが見つからない場合は、サイト構造変更とみなしFATAL終了する。
"""

from __future__ import annotations

# URL修正について:
# 公式サイト側で入口ページURLが変更された場合は、このスクリプト冒頭の BASE_URLS を修正してください。
# CSV本体のURLはコード内へ固定せず、入口ページHTMLから自動収集します。
BASE_URLS = [
    "https://www.city.toyohashi.lg.jp/45346.htm",
]

import csv
import hashlib
import json
import os
import random
import re
import shutil
import subprocess
import sys
import time
import zipfile
from datetime import datetime, timedelta, timezone
from typing import Dict, List, Tuple
from urllib.parse import unquote, urljoin, urlparse

import requests
from bs4 import BeautifulSoup, Tag


# ===============================================================
# 設定
# ===============================================================

JST = timezone(timedelta(hours=9))

DATASET_NAME = "年齢（各歳）男女別人口表"
PUBLISHER = "豊橋市"

# 対象セクション識別用。空白や全角括弧等は正規化して比較する。
TARGET_SECTION_KEYWORD = "年齢(各歳)男女別人口表"
TARGET_CSV_HEADING_KEYWORD = "CSV形式"
TARGET_MONTHS = ("04", "10")

# このスクリプトを置いたフォルダを出力基準にする。
BASE_DIR = os.path.dirname(os.path.abspath(__file__))

# 出力先:
#   <このスクリプトのあるフォルダ>/data/archive/<timestamp>/04/<元CSV名>
#   <このスクリプトのあるフォルダ>/data/archive/<timestamp>/10/<元CSV名>
DATA_ROOT = os.path.join(os.environ.get("POPULATION_DATASET_ROOT") or BASE_DIR, "data")
ARCHIVE_ROOT = os.path.join(DATA_ROOT, "archive")
os.makedirs(ARCHIVE_ROOT, exist_ok=True)

TARGET_EXTS = (".csv",)

HEADERS = {
    "User-Agent": (
        "Mozilla/5.0 (Windows NT 10.0; Win64; x64) "
        "AppleWebKit/537.36 (KHTML, like Gecko) "
        "Chrome/120.0.0.0 Safari/537.36"
    )
}

TIMEOUT = 60
MAX_RETRIES = 3
CHUNK_SIZE = 8192

# テスト用：件数制限（Noneで全件）
MAX_FILES = None  # 例: 10

# 月初10日未満は公開遅延を考慮する。
PUBLISH_GRACE_DAY = 10


def polite_sleep(base: float = 1.0) -> None:
    time.sleep(base + random.random() * 0.4)


# ===============================================================
# HTML / 年月解析
# ===============================================================

def _normalize_digits(s: str) -> str:
    return s.translate(str.maketrans("０１２３４５６７８９", "0123456789"))


def _normalize_text(s: str) -> str:
    """見出し・セル比較用の軽い正規化。"""
    s = _normalize_digits(s or "")
    s = s.replace("（", "(").replace("）", ")")
    s = s.replace("～", "~").replace("〜", "~")
    s = re.sub(r"[\s\u3000]+", "", s)
    return s


def parse_japanese_era_year(label: str) -> int | None:
    """HTML表の年ラベルを西暦へ変換する。

    例:
      平成8年  -> 1996
      平成31年 -> 2019
      令和2年  -> 2020
      令和元年 -> 2019

    重要:
      2019年10月が「平成31年」の行に置かれていても、
      行の西暦=2019・列の月=10として扱う。
    """
    s = _normalize_text(label)

    m = re.search(r"平成(元|\d{1,2})年?", s)
    if m:
        yy = 1 if m.group(1) == "元" else int(m.group(1))
        return 1988 + yy

    m = re.search(r"令和(元|\d{1,2})年?", s)
    if m:
        yy = 1 if m.group(1) == "元" else int(m.group(1))
        return 2018 + yy

    # 将来、ページ側が西暦表記へ変更された場合の保険。
    m = re.search(r"(?<!\d)(19\d{2}|20\d{2}|21\d{2})年?", s)
    if m:
        return int(m.group(1))

    return None


def extract_csv_filename_from_url(url: str) -> str | None:
    """URL path または query からCSVファイル名を推定する。"""
    try:
        path = unquote(urlparse(url).path)
        base = os.path.basename(path)
        if base and os.path.splitext(base)[1].lower() in TARGET_EXTS:
            return base
    except Exception:
        pass

    m = re.findall(r"[^/?#&=]+\.csv", unquote(url), flags=re.IGNORECASE)
    if m:
        fn = m[-1]
        if os.path.splitext(fn)[1].lower() in TARGET_EXTS:
            return fn
    return None


def _find_target_section_h2(soup: BeautifulSoup) -> Tag | None:
    key = _normalize_text(TARGET_SECTION_KEYWORD)
    for h2 in soup.find_all("h2"):
        text = _normalize_text(h2.get_text(" ", strip=True))
        if key in text:
            return h2
    return None


def _is_before_boundary(start: Tag, candidate: Tag, boundary: Tag | None) -> bool:
    """start以降で candidate が boundary（次のh2）より前にあるか確認する。"""
    if boundary is None:
        return True
    for elem in start.find_all_next():
        if elem is candidate:
            return True
        if elem is boundary:
            return False
    return False


def find_target_csv_table(soup: BeautifulSoup) -> Tag:
    """対象h2内の「CSV形式」に対応するtableだけを返す。

    見つからない場合はサイト構造変更とみなし例外にする。
    """
    section_h2 = _find_target_section_h2(soup)
    if section_h2 is None:
        raise RuntimeError(
            f"対象セクション『{TARGET_SECTION_KEYWORD}』が見つかりません。"
            "豊橋市ページのHTML構造が変更された可能性があります。"
        )

    next_h2 = section_h2.find_next("h2")

    csv_heading: Tag | None = None
    for h3 in section_h2.find_all_next("h3"):
        if next_h2 is not None and not _is_before_boundary(section_h2, h3, next_h2):
            break
        if _normalize_text(TARGET_CSV_HEADING_KEYWORD) in _normalize_text(h3.get_text(" ", strip=True)):
            csv_heading = h3
            break

    if csv_heading is None:
        raise RuntimeError(
            f"対象セクション内に『{TARGET_CSV_HEADING_KEYWORD}』見出しが見つかりません。"
            "豊橋市ページのHTML構造が変更された可能性があります。"
        )

    table = csv_heading.find_next("table")
    if table is None or (next_h2 is not None and not _is_before_boundary(csv_heading, table, next_h2)):
        raise RuntimeError(
            "対象のCSV一覧表が見つかりません。豊橋市ページのHTML構造が変更された可能性があります。"
        )

    return table


def _parse_month_header(text: str) -> str | None:
    s = _normalize_text(text)
    m = re.fullmatch(r"(\d{1,2})月(?:1日)?", s)
    if not m:
        return None
    month = int(m.group(1))
    if not 1 <= month <= 12:
        return None
    return f"{month:02d}"


def collect_target_csv_links(
    page_url: str,
    soup: BeautifulSoup,
    warn,
) -> List[Dict[str, str]]:
    """対象表からCSVリンクを抽出する。

    年月はリンク先ファイル名ではなく、HTML表の年ラベルと月列から決める。
    """
    table = find_target_csv_table(soup)
    rows = table.find_all("tr")
    if not rows:
        raise RuntimeError("対象CSV一覧表に行がありません。")

    # ヘッダ行を探す。「4月」「10月」の双方が含まれる行を優先。
    header_row: Tag | None = None
    header_cells: List[Tag] = []
    month_by_col: Dict[int, str] = {}

    for tr in rows[:5]:
        cells = tr.find_all(["th", "td"], recursive=False)
        if not cells:
            cells = tr.find_all(["th", "td"])
        temp: Dict[int, str] = {}
        for idx, cell in enumerate(cells):
            month = _parse_month_header(cell.get_text(" ", strip=True))
            if month:
                temp[idx] = month
        if "04" in temp.values() and "10" in temp.values():
            header_row = tr
            header_cells = cells
            month_by_col = temp
            break

    if header_row is None:
        raise RuntimeError("対象CSV一覧表の『4月』『10月』ヘッダを判定できません。")

    unexpected_months = sorted(set(month_by_col.values()) - set(TARGET_MONTHS))
    if unexpected_months:
        warn(
            "対象表に4月/10月以外の月列があります（自動取得対象外）: "
            + ", ".join(unexpected_months)
        )

    # ヘッダに書かれた月で、4/10以外も含めて別途検出する。
    all_header_months: List[str] = []
    for cell in header_cells:
        month = _parse_month_header(cell.get_text(" ", strip=True))
        if month:
            all_header_months.append(month)
    unexpected_all = sorted(set(all_header_months) - set(TARGET_MONTHS))
    if unexpected_all:
        warn(
            "対象表に想定外の月列を検出しました（4月/10月のみ取得します）: "
            + ", ".join(unexpected_all)
        )

    target_cols = {idx: mon for idx, mon in month_by_col.items() if mon in TARGET_MONTHS}
    if set(target_cols.values()) != set(TARGET_MONTHS):
        raise RuntimeError("対象CSV一覧表の4月/10月列を両方特定できません。")

    found: List[Dict[str, str]] = []
    seen_cells = set()

    header_seen = False
    for tr in rows:
        if tr is header_row:
            header_seen = True
            continue
        if not header_seen:
            continue

        cells = tr.find_all(["th", "td"], recursive=False)
        if not cells:
            cells = tr.find_all(["th", "td"])
        if not cells:
            continue

        # 年ラベルは原則先頭セル。取れない場合は行内先頭のth/tdを使う。
        year_label = cells[0].get_text(" ", strip=True)
        gregorian_year = parse_japanese_era_year(year_label)

        # 年が取れない行はデータ行ではない可能性が高い。
        if gregorian_year is None:
            if any(cell.find("a", href=True) for cell in cells):
                warn(f"CSVリンクを含む行ですが年を判定できません: {year_label!r}")
            continue

        for col_idx, month in target_cols.items():
            if col_idx >= len(cells):
                continue
            cell = cells[col_idx]
            a = cell.find("a", href=True)
            if a is None:
                # 平成8年4月や最新年10月など、公開前/非公開の空欄は正常。
                continue

            href = a.get("href", "").strip()
            if not href:
                continue
            abs_url = urljoin(page_url, href)
            filename = extract_csv_filename_from_url(abs_url)
            if filename is None:
                warn(
                    f"対象表の {year_label} {month}月セルにCSV以外のリンクがあります: {abs_url}"
                )
                continue

            cell_key = (gregorian_year, month, abs_url)
            if cell_key in seen_cells:
                continue
            seen_cells.add(cell_key)

            found.append({
                "source_year_label": year_label,
                "gregorian_year": str(gregorian_year),
                "month": month,
                "reference_date": f"{gregorian_year}-{month}-01",
                "link_text": a.get_text(" ", strip=True),
                "filename": filename,
                "url": abs_url,
                "source_page": page_url,
            })

    if not found:
        raise RuntimeError("対象CSV一覧表は見つかりましたが、取得対象CSVリンクが0件です。")

    found.sort(key=lambda x: (int(x["gregorian_year"]), int(x["month"]), x["url"]))
    return found


# ===============================================================
# 凍結（スナップショット）ユーティリティ
# ===============================================================

def now_jst() -> datetime:
    raise RuntimeError("now_jst は使用禁止（厳格NTPモード）。get_ntp_jst() を使用してください。")


def ensure_dir(path: str) -> None:
    os.makedirs(path, exist_ok=True)


def sha256_file(path: str) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_text(s: str) -> str:
    return hashlib.sha256(s.encode("utf-8")).hexdigest()


def zip_snapshot_folder(snapshot_root: str) -> tuple[str, str]:
    """snapshot_root/snapshot.zip と snapshot.zip.sha256 を生成する。"""
    zip_path = os.path.join(snapshot_root, "snapshot.zip")
    sha_path = zip_path + ".sha256"
    tmp_zip = zip_path + ".part"

    for p in (tmp_zip, zip_path, sha_path):
        try:
            if os.path.exists(p):
                os.remove(p)
        except Exception:
            pass

    with zipfile.ZipFile(tmp_zip, "w", compression=zipfile.ZIP_DEFLATED) as zf:
        for root, _dirs, files in os.walk(snapshot_root):
            for fn in files:
                full = os.path.join(root, fn)
                rel = os.path.relpath(full, snapshot_root)
                if rel in ("snapshot.zip", "snapshot.zip.part", "snapshot.zip.sha256"):
                    continue
                zf.write(full, arcname=rel)

    os.replace(tmp_zip, zip_path)
    zip_sha = sha256_file(zip_path)
    with open(sha_path, "w", encoding="utf-8") as f:
        f.write(f"{zip_sha}  snapshot.zip\n")
    return zip_path, zip_sha


def resolve_save_path_on_collision(save_path: str, new_sha256: str) -> str:
    """同名衝突時の保険。

    通常は豊橋市の元ファイル名をそのまま保存する。
    同一名・同一内容なら同じ保存先を使う。
    同一名・異内容が生じた場合のみ、証拠保全のためsha256接尾辞を付ける。
    （平成10年/令和10年等の命名衝突が現実化した場合は、運用設計を改めて見直す。）
    """
    try:
        if not os.path.exists(save_path):
            return save_path
        existing_sha = sha256_file(save_path)
        if existing_sha == new_sha256:
            return save_path
        base, ext = os.path.splitext(save_path)
        return f"{base}__sha256_{new_sha256[:12]}{ext}"
    except Exception:
        return save_path


def pip_freeze() -> str:
    try:
        out = subprocess.check_output(
            [sys.executable, "-m", "pip", "freeze"],
            stderr=subprocess.STDOUT,
            text=True,
        )
        return out.strip() + "\n"
    except Exception as e:
        return f"# pip freeze failed: {e}\n"


def copy_self(to_path: str) -> None:
    with open(__file__, "r", encoding="utf-8") as f:
        code = f.read()
    ensure_dir(os.path.dirname(to_path))
    with open(to_path, "w", encoding="utf-8") as g:
        g.write(code)


def write_text(path: str, content: str) -> None:
    ensure_dir(os.path.dirname(path))
    with open(path, "w", encoding="utf-8") as f:
        f.write(content)


def _count_errors_from_rows(rows: list[list[str]], status_index: int) -> int:
    cnt = 0
    for r in rows:
        try:
            s = (r[status_index] or "").strip()
        except Exception:
            continue
        if not s:
            continue
        if s != "downloaded":
            cnt += 1
    return cnt


def _write_status_and_markers(
    snapshot_root: str,
    *,
    result: str,
    started_at_iso: str,
    finished_at_iso: str | None,
    warnings: list[str],
    errors_count: int,
    extra: dict | None = None,
) -> None:
    """結果を見た瞬間に分かる形で残す。"""
    status = {
        "result": result,
        "started_at": started_at_iso,
        "finished_at": finished_at_iso or "",
        "warnings_count": len(warnings),
        "errors_count": int(errors_count),
    }
    if extra:
        status.update(extra)

    try:
        with open(os.path.join(snapshot_root, "_STATUS.json"), "w", encoding="utf-8") as f:
            json.dump(status, f, ensure_ascii=False, indent=2)
    except Exception:
        pass

    if result == "OK":
        marker = "_SUCCESS.txt"
        body = "RESULT=OK\nwarnings=0\nerrors=0\n"
    elif result == "WARN":
        marker = "_WARN.txt"
        body = f"RESULT=WARN\nwarnings={len(warnings)}\nerrors=0\n"
    elif result == "ERROR":
        marker = "_ERROR.txt"
        body = f"RESULT=ERROR\nwarnings={len(warnings)}\nerrors={errors_count}\n"
    else:
        marker = "_FATAL.txt"
        body = f"RESULT=FATAL\nwarnings={len(warnings)}\nerrors={errors_count}\n"

    try:
        write_text(os.path.join(snapshot_root, marker), body)
    except Exception:
        pass


def _move_to_failed(snapshot_root: str, archive_root: str, snapshot_id: str) -> str:
    failed_base = os.path.join(archive_root, "failed")
    ensure_dir(failed_base)
    failed_root = os.path.join(failed_base, snapshot_id)

    if os.path.exists(failed_root):
        i = 1
        while os.path.exists(failed_root + f"__{i}"):
            i += 1
        failed_root = failed_root + f"__{i}"

    try:
        shutil.move(snapshot_root, failed_root)
        return failed_root
    except Exception:
        return snapshot_root


# ===============================================================
# CSV検証 / ダウンロード
# ===============================================================

def _looks_like_html(data: bytes) -> bool:
    head = data[:4096].lstrip().lower()
    return (
        head.startswith(b"<!doctype html")
        or head.startswith(b"<html")
        or b"<html" in head[:1000]
    )


def _validate_csv_file(path: str) -> None:
    """CSVの最低限検証。生ファイル自体は一切変換しない。"""
    size = os.path.getsize(path)
    if size <= 0:
        raise ValueError("Downloaded CSV is empty")

    with open(path, "rb") as f:
        sample = f.read(min(size, 128 * 1024))

    if _looks_like_html(sample):
        raise ValueError("Downloaded content appears to be HTML, not CSV")

    # 豊橋市CSVの文字コード変更に備え、複数候補で「CSVらしさ」のみ確認する。
    decoded = None
    used_encoding = None
    for enc in ("utf-8-sig", "cp932", "shift_jis", "utf-16", "euc_jp"):
        try:
            decoded = sample.decode(enc)
            used_encoding = enc
            break
        except UnicodeDecodeError:
            continue

    if decoded is None:
        raise ValueError("Downloaded content could not be decoded as a plausible Japanese CSV")

    lines = [ln for ln in decoded.replace("\r\n", "\n").replace("\r", "\n").split("\n") if ln.strip()]
    if len(lines) < 2:
        raise ValueError(f"Downloaded content has too few non-empty lines for CSV (encoding={used_encoding})")

    # CSV形式として最低限、代表的な区切り文字があることを確認。
    # 本体は変換・再保存しない。
    first_lines = "\n".join(lines[:5])
    if "," not in first_lines and "\t" not in first_lines and ";" not in first_lines:
        raise ValueError(f"Downloaded content does not look delimited (encoding={used_encoding})")


def download_stream(url: str, save_path: str) -> Tuple[int, Dict[str, str], str, str]:
    ensure_dir(os.path.dirname(save_path))
    tmp_path = save_path + ".part"

    try:
        if os.path.exists(tmp_path):
            os.remove(tmp_path)
    except Exception:
        pass

    try:
        with requests.get(url, headers=HEADERS, stream=True, timeout=TIMEOUT) as r:
            status = r.status_code
            hdr = {
                "ETag": r.headers.get("ETag", ""),
                "Last-Modified": r.headers.get("Last-Modified", ""),
                "Content-Length": r.headers.get("Content-Length", ""),
                "Content-Type": r.headers.get("Content-Type", ""),
                "Retry-After": r.headers.get("Retry-After", ""),
                "Content-Disposition": r.headers.get("Content-Disposition", ""),
            }

            if status != 200:
                return status, hdr, "", ""

            with open(tmp_path, "wb") as f:
                for chunk in r.iter_content(chunk_size=CHUNK_SIZE):
                    if chunk:
                        f.write(chunk)

        _validate_csv_file(tmp_path)
        file_sha = sha256_file(tmp_path)

        final_path = resolve_save_path_on_collision(save_path, file_sha)
        os.replace(tmp_path, final_path)
        return status, hdr, final_path, file_sha

    except Exception:
        try:
            if os.path.exists(tmp_path):
                os.remove(tmp_path)
        except Exception:
            pass
        # save_pathの既存正常ファイルは削除しない。
        # 今回の一時ファイルだけを消す。
        raise


# ===============================================================
# 検証
# ===============================================================

def _ym_int(year: int, month: str | int) -> int:
    return year * 100 + int(month)


def _next_halfyear(year: int, month: int) -> Tuple[int, int]:
    if month == 4:
        return year, 10
    if month == 10:
        return year + 1, 4
    raise ValueError(month)


def validate_halfyear_continuity(items: List[Dict[str, str]], warn) -> None:
    """最古の実データから最新まで4月/10月の欠落がないか確認する。"""
    observed = {
        (int(it["gregorian_year"]), int(it["month"]))
        for it in items
        if it.get("gregorian_year") and it.get("month") in TARGET_MONTHS
    }
    if not observed:
        warn("4月/10月の年月一覧を作成できませんでした。")
        return

    start = min(observed)
    end = max(observed)

    # 現行ページの最初は平成8年10月（1996-10）。
    y, m = start
    missing: List[str] = []
    while (y, m) <= end:
        if (y, m) not in observed:
            missing.append(f"{y}-{m:02d}")
        y, m = _next_halfyear(y, m)

    if missing:
        warn("対象CSV一覧に4月/10月の欠落があります: " + ", ".join(missing))


def expected_latest_ym(now: datetime) -> Tuple[int, int]:
    y, m, d = now.year, now.month, now.day

    # 月初は掲載遅延を考慮し、判定上の現在月を1か月戻す。
    if d < PUBLISH_GRACE_DAY:
        m -= 1
        if m == 0:
            y -= 1
            m = 12

    if m <= 4:
        return y - 1, 10
    if m <= 10:
        return y, 4
    return y, 10


def validate_latest_reach(items: List[Dict[str, str]], now: datetime, warn) -> None:
    candidates = [
        it for it in items
        if it.get("month") in TARGET_MONTHS and it.get("gregorian_year")
    ]
    if not candidates:
        warn("最新データ年月の判定に失敗しました。")
        return

    latest = max(candidates, key=lambda it: _ym_int(int(it["gregorian_year"]), it["month"]))
    latest_y = int(latest["gregorian_year"])
    latest_m = int(latest["month"])
    expected_y, expected_m = expected_latest_ym(now)

    if _ym_int(latest_y, latest_m) < _ym_int(expected_y, expected_m):
        warn(
            "最新データまで到達できていない可能性: "
            f"取得最新={latest_y}-{latest_m:02d} / "
            f"期待={expected_y}-{expected_m:02d}"
        )


# ===============================================================
# メイン
# ===============================================================

def main() -> None:
    warnings: List[str] = []

    def warn(msg: str) -> None:
        print(f"[WARNING] {msg}")
        warnings.append(msg)

    # 厳格モード: NTP時刻取得必須（フォールバック禁止）
    try:
        import ntplib  # type: ignore
    except Exception as e:
        print(f"[ERROR] ntplib が必要です。`pip install ntplib` を実行してください: {e}")
        raise SystemExit(2)

    def _get_ntp_jst() -> Tuple[datetime, str]:
        c = ntplib.NTPClient()
        last_err = None
        for host in ("ntp.nict.jp", "pool.ntp.org"):
            try:
                resp = c.request(host, version=3, timeout=5)
                utc = datetime.fromtimestamp(resp.tx_time, tz=timezone.utc)
                return utc.astimezone(JST), host
            except Exception as e:
                last_err = e
                warn(f"NTP時刻の取得に失敗（{host}）: {e}")
        raise RuntimeError(f"NTP時刻が取得できないため中止します（フォールバック禁止）: {last_err}")

    run_ts, ntp_server_started = _get_ntp_jst()
    started_at = run_ts
    t0_monotonic = time.monotonic()
    snapshot_id = run_ts.strftime("%Y-%m-%dT%H%M%S%z")
    snapshot_root = os.path.join(ARCHIVE_ROOT, snapshot_id)
    ensure_dir(snapshot_root)

    try:
        # tools 同梱
        tools_dir = os.path.join(snapshot_root, "tools")
        ensure_dir(tools_dir)
        script_copy_path = os.path.join(tools_dir, "download_script.py")
        copy_self(script_copy_path)
        write_text(os.path.join(tools_dir, "requirements.txt"), pip_freeze())
        write_text(os.path.join(tools_dir, "run_command.txt"), "python tools/download_script.py\n")
        write_text(
            os.path.join(tools_dir, "origin.txt"),
            "\n".join([
                f"original_script_filename: {os.path.basename(__file__)}",
                "executable_script: tools/download_script.py",
                "repro_command: python tools/download_script.py",
            ]) + "\n",
        )

        # README
        write_text(
            os.path.join(snapshot_root, "_README.txt"),
            "\n".join([
                f"Dataset: {DATASET_NAME}",
                f"Publisher: {PUBLISHER}",
                f"Snapshot: {snapshot_id} (JST)",
                "",
                "This folder is an immutable archive snapshot of the official distributed files.",
                "DO NOT edit/overwrite files in this snapshot.",
                "Use a separate 'raw' (working copy) layer for any processing.",
                "",
                "CSV files are stored without re-encoding or modification.",
                "04/ contains all April files; 10/ contains all October files.",
                "Official original filenames are preserved unless an exceptional same-name/different-content collision occurs.",
                "",
                "Year/month classification is derived from the official HTML table row/column, NOT from filenames.",
                "This is necessary because Toyohashi City filenames have historical naming variations.",
                "",
                "Integrity can be verified by sha256 hashes recorded in _manifest_download.csv.",
                "",
                "--------------------------------------------------",
                "URL修正について（重要）",
                "--------------------------------------------------",
                "公式サイト側で入口ページURLが変更された場合は、",
                "スクリプト冒頭の BASE_URLS を修正してください。",
                "",
                "■ 取得対象",
                "『年齢(各歳)男女別人口表(平成8年10月～)』セクション内の",
                "『CSV形式』表に掲載された4月・10月CSVだけを取得します。",
                "年齢3区分・5歳階級等、同一ページ上の別CSVは取得しません。",
                "",
                "■ 重要な仕様",
                "CSVファイル本体のURLはコード内に固定記述していません。",
                "BASE_URLS に指定されたページのHTMLから自動的に取得します。",
                "年月はファイル名ではなく、HTML表の年行・月列から確定します。",
                "",
                "■ 再現性について",
                "実行時に使用された BASE_URLS は _run_meta.json に保存されます。",
                "入口ページHTMLも source_pages/ に保存されます。",
                "",
                "■ 注意事項",
                "入口ページのHTML構造が変更され、対象表を検出できなくなった場合はFATAL終了します。",
            ]),
        )

        with open(__file__, "r", encoding="utf-8") as f:
            script_text = f.read()
        script_sha = sha256_text(script_text)

        # -----------------------------------------------------------
        # 1) 入口ページ取得 + source HTML保存 + 対象CSVリンク収集
        # -----------------------------------------------------------
        found: List[Dict[str, str]] = []
        source_pages_dir = os.path.join(snapshot_root, "source_pages")
        ensure_dir(source_pages_dir)
        source_pages_rows: List[List[str]] = [[
            "index", "requested_url", "final_url", "saved_html",
            "status_code", "content_type", "content_length", "date",
            "last_modified", "etag", "sha256",
        ]]

        for idx, page_url in enumerate(BASE_URLS, start=1):
            print(f"取得中: {page_url}")
            resp = requests.get(page_url, headers=HEADERS, timeout=TIMEOUT)
            resp.raise_for_status()

            html_bytes = resp.content
            html_sha = hashlib.sha256(html_bytes).hexdigest()
            html_name = f"{idx:02d}_{sha256_text(page_url)[:12]}.html"
            html_path = os.path.join(source_pages_dir, html_name)
            with open(html_path, "wb") as f_html:
                f_html.write(html_bytes)

            source_pages_rows.append([
                str(idx),
                page_url,
                resp.url,
                os.path.join("source_pages", html_name),
                str(resp.status_code),
                resp.headers.get("Content-Type", ""),
                resp.headers.get("Content-Length", ""),
                resp.headers.get("Date", ""),
                resp.headers.get("Last-Modified", ""),
                resp.headers.get("ETag", ""),
                html_sha,
            ])

            resp.encoding = resp.apparent_encoding
            soup = BeautifulSoup(resp.text, "html.parser")
            page_items = collect_target_csv_links(resp.url, soup, warn)
            found.extend(page_items)

        with open(os.path.join(snapshot_root, "_source_pages.csv"), "w", encoding="utf-8", newline="") as f_sp:
            csv.writer(f_sp).writerows(source_pages_rows)

        # exact duplicate除去（同じ年月・同じURLだけ）
        seen = set()
        links: List[Dict[str, str]] = []
        for it in found:
            key = (it["gregorian_year"], it["month"], it["url"])
            if key in seen:
                continue
            seen.add(key)
            links.append(it)

        # 同じ年月に複数URLがある場合は警告。
        by_ym: Dict[Tuple[str, str], List[str]] = {}
        for it in links:
            by_ym.setdefault((it["gregorian_year"], it["month"]), []).append(it["url"])
        for (yy, mm), urls in by_ym.items():
            if len(urls) > 1:
                warn(f"同じ年月 {yy}-{mm} に複数CSVリンクがあります: {' | '.join(urls)}")

        validate_halfyear_continuity(links, warn)

        if MAX_FILES is not None:
            links = links[:MAX_FILES]

        print(f"総発見ファイル数: {len(links)}")
        if not links:
            raise RuntimeError("取得対象CSVが0件のため中止します。")

        # -----------------------------------------------------------
        # 2) ダウンロード
        # -----------------------------------------------------------
        manifest_path = os.path.join(snapshot_root, "_manifest_download.csv")
        rows: List[List[str]] = []
        download_count: Dict[str, int] = {"04": 0, "10": 0}

        for it in links:
            url = it["url"]
            source_page = it["source_page"]
            filename = it["filename"]
            month = it["month"]

            if month not in TARGET_MONTHS:
                warn(f"想定外の月のためスキップ: {it}")
                continue

            save_dir = os.path.join(snapshot_root, month)
            ensure_dir(save_dir)
            save_path = os.path.join(save_dir, filename)

            for attempt in range(1, MAX_RETRIES + 1):
                status = None
                hdr: Dict[str, str] = {}
                try:
                    status, hdr, saved_path, file_sha = download_stream(url, save_path)

                    if status == 200:
                        downloaded_at = (
                            started_at + timedelta(seconds=(time.monotonic() - t0_monotonic))
                        ).isoformat()
                        polite_sleep(1.0)
                        download_count[month] = download_count.get(month, 0) + 1

                        if os.path.basename(saved_path) != filename:
                            warn(
                                "同一月フォルダ内で同名・異内容のCSVが衝突したため、"
                                f"証拠保全用の別名で保存しました: {filename} -> {os.path.basename(saved_path)}"
                            )

                        rows.append([
                            it["source_year_label"],
                            it["gregorian_year"],
                            month,
                            it["reference_date"],
                            it["link_text"],
                            filename,
                            os.path.basename(saved_path),
                            url,
                            source_page,
                            downloaded_at,
                            str(status),
                            hdr.get("Content-Length", ""),
                            hdr.get("Last-Modified", ""),
                            hdr.get("ETag", ""),
                            hdr.get("Content-Type", ""),
                            hdr.get("Content-Disposition", ""),
                            file_sha,
                            "downloaded",
                        ])
                        print(f"OK: {it['gregorian_year']}-{month} {filename}")
                        break

                    if status == 429 or (status is not None and status >= 500):
                        backoff = min(30, 2 ** (attempt - 1))
                        ra = hdr.get("Retry-After", "")
                        if ra.isdigit():
                            backoff = max(backoff, int(ra))
                        print(
                            f"RETRY: status={status} attempt={attempt}/{MAX_RETRIES} "
                            f"wait={backoff}s {filename}"
                        )
                        time.sleep(backoff)
                        if attempt == MAX_RETRIES:
                            raise RuntimeError(f"HTTP status={status}")
                        continue

                    raise RuntimeError(f"HTTP status={status}")

                except Exception as e:
                    if attempt == MAX_RETRIES:
                        downloaded_at = (
                            started_at + timedelta(seconds=(time.monotonic() - t0_monotonic))
                        ).isoformat()
                        rows.append([
                            it["source_year_label"],
                            it["gregorian_year"],
                            month,
                            it["reference_date"],
                            it["link_text"],
                            filename,
                            filename,
                            url,
                            source_page,
                            downloaded_at,
                            "" if status is None else str(status),
                            hdr.get("Content-Length", ""),
                            hdr.get("Last-Modified", ""),
                            hdr.get("ETag", ""),
                            hdr.get("Content-Type", ""),
                            hdr.get("Content-Disposition", ""),
                            "",
                            f"error: {e}",
                        ])
                        print(f"FAILED: {it['gregorian_year']}-{month} {filename} ({e})")
                    else:
                        backoff = min(30, 2 ** (attempt - 1))
                        print(
                            f"RETRY(EX): attempt={attempt}/{MAX_RETRIES} "
                            f"wait={backoff}s {filename} err={e}"
                        )
                        time.sleep(backoff)

        # -----------------------------------------------------------
        # 3) 検証
        # -----------------------------------------------------------
        downloaded_items: List[Dict[str, str]] = []
        for r in rows:
            if len(r) >= 18 and r[17] == "downloaded":
                downloaded_items.append({
                    "gregorian_year": r[1],
                    "month": r[2],
                })

        # HTML上で発見した対象件数と成功件数の一致を確認。
        if len(downloaded_items) != len(links):
            warn(
                f"対象リンク数とダウンロード成功数が一致しません: "
                f"対象={len(links)} / 成功={len(downloaded_items)}"
            )

        # 最新年月の到達判定は、ファイル名ではなくHTML由来の年月で行う。
        now_est = run_ts + timedelta(seconds=(time.monotonic() - t0_monotonic))
        validate_latest_reach(downloaded_items, now_est, warn)

        if warnings:
            write_text(os.path.join(snapshot_root, "_WARNINGS.txt"), "\n".join(warnings) + "\n")
            print("\n[WARNING] _WARNINGS.txt を出力しました（snapshot_root 直下）。\n")

        # -----------------------------------------------------------
        # 4) マニフェスト
        # -----------------------------------------------------------
        with open(manifest_path, "w", newline="", encoding="utf-8-sig") as f:
            w = csv.writer(f)
            w.writerow([
                "source_year_label",
                "gregorian_year",
                "month",
                "reference_date",
                "link_text",
                "filename_original",
                "filename_saved",
                "url",
                "source_page",
                "downloaded_at",
                "http_status",
                "content_length",
                "last_modified",
                "etag",
                "content_type",
                "content_disposition",
                "sha256",
                "status",
            ])
            w.writerows(rows)

        finished_at, ntp_server_finished = _get_ntp_jst()

        # -----------------------------------------------------------
        # 5) run_meta
        # -----------------------------------------------------------
        meta = {
            "dataset": DATASET_NAME,
            "publisher": PUBLISHER,
            "snapshot_id": snapshot_id,
            "started_at": started_at.isoformat(),
            "finished_at": finished_at.isoformat(),
            "ntp_server_started": ntp_server_started,
            "ntp_server_finished": ntp_server_finished,
            "elapsed_monotonic_sec": round(time.monotonic() - t0_monotonic, 6),
            "script_name": os.path.basename(__file__),
            "script_sha256": script_sha,
            "python_version": sys.version,
            "base_urls": BASE_URLS,
            "target_exts": list(TARGET_EXTS),
            "target_section_keyword": TARGET_SECTION_KEYWORD,
            "target_csv_heading_keyword": TARGET_CSV_HEADING_KEYWORD,
            "target_months": list(TARGET_MONTHS),
            "publish_grace_day": PUBLISH_GRACE_DAY,
            "classification_source": "official HTML table row(year) + column(month); filenames are not used for date classification",
            "outputs": {
                "snapshot_root": snapshot_root,
                "manifest_csv": os.path.basename(manifest_path),
                "tools_dir": "tools",
                "month_dirs": list(TARGET_MONTHS),
            },
            "counts_by_month": download_count,
            "discovered_target_links": len(links),
        }
        with open(os.path.join(snapshot_root, "_run_meta.json"), "w", encoding="utf-8") as f:
            json.dump(meta, f, ensure_ascii=False, indent=2)

        # -----------------------------------------------------------
        # 6) 結果判定・ZIP凍結・read-only
        # -----------------------------------------------------------
        errors_count = _count_errors_from_rows(rows, status_index=17)
        if errors_count > 0:
            result = "ERROR"
        elif warnings:
            result = "WARN"
        else:
            result = "OK"

        _write_status_and_markers(
            snapshot_root,
            result=result,
            started_at_iso=started_at.isoformat(),
            finished_at_iso=finished_at.isoformat(),
            warnings=warnings,
            errors_count=errors_count,
        )

        zip_path, zip_sha = zip_snapshot_folder(snapshot_root)
        print(f"snapshot.zip sha256={zip_sha}")

        if result in ("OK", "WARN"):
            print("\nNOTE: スナップショットは ZIP + sha256 により凍結されました。")
            if os.name == "nt":
                subprocess.run(f'attrib +R /S /D "{snapshot_root}\\*"', shell=True, check=True)
            else:
                print("[NOTE] Windows以外のため attrib +R は適用していません。")
        else:
            print("[NOTE] 結果=ERROR のため attrib +R は適用しません（再処理・掃除を優先）。")

        if result == "ERROR":
            moved_from = snapshot_root
            snapshot_root = _move_to_failed(snapshot_root, ARCHIVE_ROOT, snapshot_id)
            _write_status_and_markers(
                snapshot_root,
                result=result,
                started_at_iso=started_at.isoformat(),
                finished_at_iso=finished_at.isoformat(),
                warnings=warnings,
                errors_count=errors_count,
                extra={"moved_from": moved_from, "moved_to": snapshot_root},
            )
            print(f"\n[ERROR] 一部のダウンロードが失敗したため failed に退避しました: {snapshot_root}")
        elif result == "OK":
            print("\n[OK] 警告なし・失敗なしで完了しました。")
        else:
            print("\n[WARN] 警告はありますが、致命的失敗なく完了しました。")

    except Exception as e:
        # 失敗時にも証拠を消さず、FATALを明示してfailedへ退避する。
        try:
            warn(f"RUN FAILED: {e}")
        except Exception:
            pass

        try:
            if warnings:
                try:
                    write_text(os.path.join(snapshot_root, "_WARNINGS.txt"), "\n".join(warnings) + "\n")
                except Exception:
                    pass

            _write_status_and_markers(
                snapshot_root,
                result="FATAL",
                started_at_iso=started_at.isoformat(),
                finished_at_iso="",
                warnings=warnings,
                errors_count=0,
                extra={"exception": str(e)},
            )

            if os.name == "nt":
                try:
                    subprocess.run(f'attrib -R /S /D "{snapshot_root}\\*"', shell=True, check=True)
                except Exception:
                    pass

            moved_from = snapshot_root
            snapshot_root = _move_to_failed(snapshot_root, ARCHIVE_ROOT, snapshot_id)

            _write_status_and_markers(
                snapshot_root,
                result="FATAL",
                started_at_iso=started_at.isoformat(),
                finished_at_iso="",
                warnings=warnings,
                errors_count=0,
                extra={"exception": str(e), "moved_from": moved_from, "moved_to": snapshot_root},
            )
            print(f"[FATAL] 実行に失敗しました（削除せず failed に退避）: {snapshot_root}")
        except Exception:
            print(f"[FATAL] 実行に失敗しました: {e}")
        raise SystemExit(1)


if __name__ == "__main__":
    main()
