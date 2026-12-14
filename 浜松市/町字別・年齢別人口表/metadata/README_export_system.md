# 40代CSV/RDS書き出しシステムの運用メモ

## 基本方針

30代DuckDBでは、元データ由来の人口データを書き換えない。
known_area_set_changes.csv に登録された町字集合差分は、33工程でマーキングするだけにする。
地区所属の再配置、除外、別地区ファイルへの包含は、40代の書き出し時だけ export_area_treatment_rules.csv に基づいて行う。

## export_profiles.yml

どのDuckDBテーブルを、どの列で、CSV/RDSへ書き出すかを定義する。
高齢化率・平均年齢などの計算方法は metadata/indicator_definitions.R で管理するため、export_profiles.ymlには書かない。

## export_area_treatment_rules.csv

33工程で requires_export_decision=TRUE とされた町字・地区について、書き出し時にどう扱うかを明示する。
主な treatment_action は keep_observed / include_in_target_export_district / exclude_from_export / manual_stop / split_required。

## area_export_order.csv

地区別CSV/RDS内で、地区全体と町字の並び順を固定するためのファイル。
area_sort_order=0 は地区全体、1以降は地区内町字に使う。
三ヶ日地区のように町字順序を固定したい場合は、このCSVを手動で調整する。
