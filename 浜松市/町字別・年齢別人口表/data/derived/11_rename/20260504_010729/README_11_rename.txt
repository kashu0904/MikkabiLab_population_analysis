# 11 rename result

audit_run_dir: C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表/data/derived/10_copy_audit/20260504_010303
rename_run_root: C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表/data/derived/11_rename/20260504_010729

## rule
Only rows approved by baseline in rename_plan.csv were renamed.
The original archive under data/archive was not modified.
Original download metadata is not physically copied forward; it is inherited by reference through process_manifest.json.

## outputs
run root: canonicalized files for the next shaping/duckdb step
rename_log.csv: old path -> new path and status
post_rename_audit.csv: filename check after rename
post_rename_irregularities.csv: should be empty; if not, this step stops
rename_plan_canonical_errors.csv: should be empty; verifies new_rel_path before rename
dataset_file_lineage.csv: source archive file -> copied file -> renamed file with sha256
dataset_file_lineage_missing_files.csv: should be empty; verifies lineage paths
process_manifest.json: lineage reference to 10_copy_audit and inherited 00 download snapshot

