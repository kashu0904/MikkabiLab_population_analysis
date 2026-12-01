Dataset: 区別・町字別世帯数人口
Publisher: 浜松市
Snapshot: 2026-04-27T134129+0900 (JST)

This folder is an immutable archive snapshot of the official distributed files.
DO NOT edit/overwrite files in this snapshot.
Use a separate 'raw' (working copy) layer for any processing.

Integrity can be verified by sha256 hashes recorded in _manifest_download.csv.
Bucket rule: 2005-06 and earlier = 合併前, 2005-07..2023-12 = 再編前, 2024-01 and later = 再編後.

--------------------------------------------------
URL修正について（重要）
--------------------------------------------------
本スクリプトは、公式サイト上の入口ページ（BASE_URLS）から
Excelファイルのリンクを自動収集する仕組みです。

■ URL変更時の対応
公式サイト側でページURLが変更された場合は、
スクリプト冒頭の BASE_URLS を修正してください。

■ 重要な仕様
Excelファイル本体のURLはコード内に固定記述していません。
BASE_URLS に指定されたページのHTMLから自動的に取得します。

■ 再現性について
実行時に使用された BASE_URLS は _run_meta.json に保存されます。
これにより取得条件を後から追跡可能です。

■ 注意事項
入口ページのHTML構造が変更された場合、
リンク抽出処理の修正が必要になる可能性があります。