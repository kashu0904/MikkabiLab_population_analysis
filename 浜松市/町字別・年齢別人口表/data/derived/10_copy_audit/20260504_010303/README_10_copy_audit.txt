# 10 copy audit result

source_snapshot_id: 2026-05-02T213754+0900
source_snapshot_root: C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表/data/archive/2026-05-02T213754+0900
baseline_file: C:/Users/pirat/Documents/MikkabiLab_population_analysis/浜松市/町字別・年齢別人口表/data/derived/_baseline/filename_irregularities/baseline_filename_irregularities_2026-05-01_v2_strict_canonical.csv

## rule
The archive snapshot under data/archive is immutable.
This step copies only Excel files into the run root and audits filenames.
Original download metadata is not physically copied forward; it is referenced from process_manifest.json.
Only irregularities already present in the fixed baseline are approved for automatic rename.
New irregularities or missing baseline irregularities require human review.

## outputs
copy_manifest.csv: copied files and sha256. sha256 is inherited from 00 manifest when possible, otherwise computed in 10
filename_audit_all.csv: all copied Excel files and filename judgement
filename_irregularities.csv: current irregular files
rename_plan.csv: input for 11_rename_files_from_plan.R
manual_review_required.csv: rows requiring human confirmation
baseline_comparison.csv: comparison with fixed baseline
folder_summary.csv: irregularity count by leaf folder
rename_plan_canonical_errors.csv: should be empty; canonicalization safety check
process_manifest.json: lineage reference to 00 download snapshot and this step outputs

