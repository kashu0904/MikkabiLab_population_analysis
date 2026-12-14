"""Compatibility entry point for the population dataset downloader."""
import os
from pathlib import Path
import runpy

_original = Path(__file__).resolve()
_data_root = os.environ.get("POPULATION_DATASET_ROOT")
os.environ.setdefault("POPULATION_DATASET_ROOT", str(_original.parent))
try:
    _implementation = runpy.run_path(str(_original.parents[2] / "自治体別人口/浜松市/取込/取得/00_浜松市の町字別・年齢別人口Excelを取得して保存.py"), run_name=__name__)
finally:
    if _data_root is None:
        os.environ.pop("POPULATION_DATASET_ROOT", None)
    else:
        os.environ["POPULATION_DATASET_ROOT"] = _data_root
globals().update({key: value for key, value in _implementation.items() if not key.startswith("__")})
