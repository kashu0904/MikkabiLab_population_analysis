"""List and run the population pipeline for a municipality."""
import argparse
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parent
CODE = ROOT / "population_pipeline"
REGISTRY = ROOT / "config" / "population_pipeline.json"


def read_json(path):
    return json.loads(path.read_text(encoding="utf-8-sig"))


def parse_inputs(raw_inputs, steps, stages, parser):
    supported = {key for step in steps for key in stages[step].get("inputs", ())}
    inputs = {}
    for value in raw_inputs:
        key, separator, directory = value.partition("=")
        if not separator or not directory or key not in supported:
            parser.error(f"--input expects one of {sorted(supported)} as STAGE=DIRECTORY")
        if key in inputs:
            parser.error(f"duplicate --input for {key}")
        path = Path(directory).expanduser().resolve()
        if not path.is_dir():
            parser.error(f"input directory is unavailable: {path}")
        inputs[key] = str(path)
    return inputs


def main(argv=None):
    registry = read_json(REGISTRY)
    municipalities = registry["municipalities"]
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    listing = commands.add_parser("list", help="show municipalities or their stages")
    listing.add_argument("municipality", nargs="?", choices=municipalities)
    run = commands.add_parser("run", help="run a stage or a preset sequence")
    run.add_argument("municipality", choices=municipalities)
    run.add_argument("step", help="stage or recipe from the list command")
    run.add_argument("--input", action="append", default=[], metavar="STAGE=DIRECTORY")
    run.add_argument("--workspace", type=Path, help="municipality workspace containing data/ and metadata/")
    run.add_argument("--figures-root", type=Path, help="parent of the municipality's figure folder")
    run.add_argument("--settings", type=Path, help="JSON object of settings for a single R stage")
    run.add_argument("--rscript", default="Rscript", help="path to Rscript when it is outside PATH")
    run.add_argument("--year", type=int, help="year for a Jichikai download, table or figure stage")
    run.add_argument("--dry-run", action="store_true")
    args = parser.parse_args(argv)

    if args.municipality is None:
        for key, municipality in municipalities.items():
            print(f"{key:12} {municipality['name']}")
        return 0

    municipality = municipalities[args.municipality]
    projection_stages = registry["projection_stages"] if municipality.get("projection") else {}
    stages = {**registry["shared_stages"], **projection_stages, **municipality["stages"]}
    recipes = {
        name: steps for name, steps in registry.get("common_recipes", {}).items()
        if all(step in stages for step in steps)
    }
    recipes.update(municipality.get("recipes", {}))
    if args.command == "list":
        for key, item in stages.items():
            inputs = ", ".join(item.get("inputs", ()))
            upstream = f"  [input: {inputs}]" if inputs else ""
            print(f"{key:24} {item['label']}{upstream}")
        for key, steps in recipes.items():
            print(f"{key:24} {' -> '.join(steps)}")
        return 0

    steps = recipes.get(args.step, [args.step])
    if unknown := set(steps) - stages.keys():
        run.error(f"unknown stage {', '.join(sorted(unknown))}; use list {args.municipality}")
    inputs = parse_inputs(args.input, steps, stages, run)
    workspaces = {
        step: (args.workspace or ROOT / stages[step].get("workspace", municipality["workspace"]))
        .expanduser().resolve()
        for step in steps
    }
    if args.year is not None:
        if not all(stages[step].get("accepts_year") for step in steps):
            run.error("--year is available for Jichikai download, table and figure stages")
        if not 1000 <= args.year <= 9999:
            run.error("--year must be a four-digit year")
    figures_root = (args.figures_root or ROOT / "figures").expanduser().resolve()
    settings = None
    if args.settings:
        if len(steps) != 1 or not stages[steps[0]]["script"].endswith(".R"):
            run.error("--settings is available for a single R stage")
        try:
            settings = read_json(args.settings)
        except (OSError, ValueError) as exc:
            run.error(f"cannot read --settings: {exc}")
        if not isinstance(settings, dict) or not all(re.fullmatch(r"[A-Z][A-Z0-9_]*", key) for key in settings):
            run.error("--settings must be an object with uppercase R setting names")

    print(f"{municipality['name']}: {' -> '.join(steps)}", flush=True)
    if args.dry_run:
        for workspace in dict.fromkeys(workspaces.values()):
            print(f"Workspace: {workspace}")
        for namespace in dict.fromkeys(stages[step].get("figure_namespace", municipality["name"]) for step in steps):
            print(f"Figures:   {figures_root / namespace}")
        for step in steps:
            print(f"{step:24} {stages[step]['script']}")
        return 0

    if any(stages[step]["script"].endswith(".R") for step in steps) and not shutil.which(args.rscript):
        run.error("Rscript is required; provide --rscript or add it to PATH")

    # Each stage records its own successful output for any following stages.
    with tempfile.TemporaryDirectory(prefix="population-pipeline-") as scratch:
        for index, step in enumerate(steps):
            item = stages[step]
            workspace = workspaces[step]
            script = ROOT / item["script"]
            stage_settings = settings
            if args.year is not None and script.suffix == ".R":
                if settings and "TARGET_YEAR" in settings:
                    run.error("specify the year once via --year or TARGET_YEAR")
                stage_settings = {**(settings or {}), "TARGET_YEAR": args.year}
            record = Path(scratch) / f"{step}.txt"
            needs_output = any(step in stages[later].get("inputs", ()) for later in steps[index + 1:])
            if needs_output and not item.get("result"):
                run.error(f"recipe has no result configured for {step}")
            request = {
                "municipality": args.municipality,
                "stage": step,
                "workspace": str(workspace),
                "figures_root": str(figures_root),
                "inputs": {key: inputs[key] for key in item.get("inputs", ()) if key in inputs},
                "settings": stage_settings,
                "record": str(record) if needs_output else "",
            }
            env = os.environ.copy()
            env["POPULATION_PIPELINE_REQUEST"] = json.dumps(request, ensure_ascii=True)
            env["POPULATION_DATASET_ROOT"] = str(workspace)
            env["PYTHONUTF8"] = "1"
            if script.suffix == ".py":
                command = [sys.executable, "-B", str(script)]
                if args.year is not None:
                    command.extend(["--year", str(args.year)])
            else:
                if os.name == "nt":
                    # Windows R uses the system UTF-8 locale; POSIX C.UTF-8 is not a Windows locale name.
                    for key in ("LC_ALL", "LC_CTYPE", "LANG"):
                        if env.get(key) == "C.UTF-8":
                            env.pop(key)
                command = [args.rscript, "--vanilla", str(CODE / "run_stage.R")]
            print(f"[{step}] {item['label']}", flush=True)
            try:
                result = subprocess.run(command, cwd=ROOT, env=env, check=False)
            except OSError as exc:
                run.error(f"cannot start {step}: {exc}")
            if result.returncode:
                return result.returncode
            if needs_output:
                if not record.is_file():
                    run.error(f"{step} did not report a completed output")
                output = Path(record.read_text(encoding="utf-8").strip())
                if not output.is_dir():
                    run.error(f"{step} reported an unavailable output: {output}")
                inputs[step] = str(output)
    return 0


if __name__ == "__main__":
    if os.name == "nt":
        sys.stdout.reconfigure(encoding="utf-8")
        sys.stderr.reconfigure(encoding="utf-8")
    raise SystemExit(main())
