"""旧パスから自治会ダウンローダーを起動する互換入口。"""
from pathlib import Path
import runpy

root = Path(__file__).resolve().parents[1]
globals().update({key: value for key, value in runpy.run_path(
    str(root / "population_pipeline/jichikai/acquisition/浜松市自治連合会の自治会別世帯数・法人格を取得.py"), run_name=__name__
).items() if not key.startswith("__")})
