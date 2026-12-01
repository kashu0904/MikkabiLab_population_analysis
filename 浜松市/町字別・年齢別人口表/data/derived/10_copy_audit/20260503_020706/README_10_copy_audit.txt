10_copy_audit_filename_variants

この工程は data/archive の最新スナップショットを自動検出し、Excelファイルをこのrunフォルダ直下にコピーしたうえで、ファイル名の揺れを監査する。
working_copy/ フォルダは作らない。
data/archive は変更しない。

project_root: C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表
snapshot_root: C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表/data/archive/2026-05-02T213754+0900
run_root: C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表/data/derived/10_copy_audit/20260503_020706

主な出力:
- 再編後/・再編前/・政令指定都市移行前/: コピーされたExcelファイル群
- copy_manifest.csv: コピー元・コピー先・URL・取得日時・ETag・Last-Modified・sha256の対応
- filename_audit_all.csv: 全ファイルのファイル名監査
- filename_irregularities.csv: 揺れの一覧
- rename_plan.csv: 既知揺れとして自動リネーム可能な一覧
- manual_review_required.csv: 人手確認が必要な未知揺れ
- process_manifest.json: この工程の来歴記録
