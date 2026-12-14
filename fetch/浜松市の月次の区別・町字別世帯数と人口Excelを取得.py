"""旧パスから浜松市の月次世帯数ダウンローダーを起動する互換入口。"""
from pathlib import Path
import runpy

root = Path(__file__).resolve().parents[1]
globals().update({key: value for key, value in runpy.run_path(
    str(root / "自治体別人口/浜松市/人口実績/households/浜松市の月次の区別・町字別世帯数と人口Excelを取得.py"), run_name=__name__
).items() if not key.startswith("__")})
