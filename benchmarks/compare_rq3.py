#!/usr/bin/env python3
"""RQ3: repeated mean estimates versus execution time, including Siren.

Build: (cd lean && lake build sampling-bench determinize)
Run: python3 benchmarks/compare_rq3.py --output results/rq3-siren-det
Small validation: add --sizes 100 300 1000 --replicates 10 --label validation
Requires matplotlib in this Python; Siren uses --siren-python separately.

Uses the original RQ3 validation and summary functions. Each replicate has a
fresh process, 1,000 untimed warmup executions by default, and a disjoint seed
block. Timing includes execution and online moments for EVERY method. All
compilation, determinization, process startup, file reading, warmup and output
are excluded. Siren evaluates
independent particles and their symbolic means, without resampling; only hard
conditioning is supported. No Siren source or environment files are modified.
"""

from __future__ import annotations

import argparse
import csv
from dataclasses import fields, is_dataclass, replace
from datetime import datetime, timezone
import json
import math
import os
from pathlib import Path
import platform
import re
import struct
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True
HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
APPROX = HERE / "approx"
sys.path.insert(0, str(ROOT / "tools"))
import benchmark_estimator_variance as original
from compare_rq2 import Moments

LEGACY_SUBJECTS = ("source", "determinized", "ssi", "ds")
SIREN_METHODS = {"ssi": "ssi", "ds": "ds", "ssi_sample": "ssi", "ds_sample": "ds"}
ALL_SAMPLE = ("ssi_sample", "ds_sample")
SUBJECTS = (*LEGACY_SUBJECTS, *ALL_SAMPLE)
LABELS = dict(source="Source", determinized="Determinize", ssi="Siren SSI", ds="Siren DS",
              ssi_sample="Siren SSI (all-sample)", ds_sample="Siren DS (all-sample)")


def siren_path(model, subject):
    directory = APPROX / "siren-all-sample" if subject in ALL_SAMPLE else APPROX
    return directory / f"{model}.si"


def all_sample_version(node):
    """Change only LetRV annotations; used to verify saved variants before timing."""
    from siren.grammar import Annotation, LetRV
    if is_dataclass(node):
        values = {f.name: all_sample_version(getattr(node, f.name)) for f in fields(node)}
        if isinstance(node, LetRV):
            values["annotation"] = Annotation.sample
        return replace(node, **values)
    if isinstance(node, list):
        return [all_sample_version(x) for x in node]
    if isinstance(node, tuple):
        return tuple(all_sample_version(x) for x in node)
    return node


def worker(args):
    sys.path.insert(0, str(args.siren_root))
    sys.setrecursionlimit(5000)
    from siren import parser
    from siren.evaluate import SMC
    from siren.inference import SSIState, DSState
    from siren.inference.interface import Particle

    path = siren_path(args.worker_model, args.worker)
    program = parser.parse_program(path.read_text())
    if args.worker in ALL_SAMPLE:
        source = parser.parse_program(siren_path(args.worker_model, "ssi").read_text())
        if program != all_sample_version(source):
            raise ValueError("all-sample translation must differ only in random-binding annotations")
    functions = {f.name: f for f in program.functions}
    state_type = {"ssi": SSIState, "ds": DSState}[SIREN_METHODS[args.worker]]
    handler = SMC()
    value = handler.value()
    directory = str(APPROX)  # Keep relative library resolution identical for copies.

    def sample(count, seed):
        moments, rejected = Moments(), 0
        for i in range(count):
            state = state_type(value, seed=seed + i)
            particle = handler.evaluate_particle(Particle(program.main, state), functions, directory)
            if not particle.finished:
                raise ValueError("resampling unsupported by the independent-execution protocol")
            if particle.score == -math.inf:
                rejected += 1
                continue
            if particle.score != 0.0:
                raise ValueError("only hard conditioning (log weights 0/-inf) is supported")
            moments.add(float(particle.state.mean(particle.final_expr)))
        return moments, rejected

    sample(args.warmup, 2**64 - args.warmup)
    started = time.perf_counter_ns()
    moments, rejected = sample(args.worker_samples, args.worker_seed)
    elapsed = time.perf_counter_ns() - started
    bits = lambda x: int.from_bytes(struct.pack(">d", x), "big")
    print(json.dumps(dict(requested=args.worker_samples, returned=moments.count,
                         rejected=rejected, failed=0, first_failure="", sampling_ns=elapsed,
                         mean_bits=bits(moments.mean), m2_bits=bits(moments.m2)), allow_nan=False))


def trials(models, sizes, replicates, available, methods=None, available_all_sample=None):
    seed = 0
    for model in models:
        subjects = tuple(s for s in (methods or LEGACY_SUBJECTS)
                         if s in ["source", "determinized"]
                         or (s in ["ssi", "ds"] and model in available)
                         or (s in ALL_SAMPLE and model in (available_all_sample or [])))
        for size in sizes:
            for replicate in range(replicates):
                # Generalize RQ3's alternating order to a rotation of all methods.
                offset = replicate % len(subjects)
                for subject in subjects[offset:] + subjects[:offset]:
                    yield dict(benchmark=model, samples=size, replicate=replicate,
                               subject=subject, seed=seed)
                seed += size


def save_json(path, value):
    path.write_text(json.dumps(value, indent=2, allow_nan=False) + "\n")


def fingerprints(paths):
    return {str(p.relative_to(ROOT)) if p.is_relative_to(ROOT) else str(p): original.sha256(p)
            for p in paths}


def ratio(a, b):
    return a / b if b > 0 else None


def fmt(x):
    return "n/a" if x is None else f"{x:.4g}"


def frontend_nanoseconds(binary, model, timeout):
    """Use precisely the internal --det-only timer used by RQ1, not wall time."""
    result = subprocess.run([str(binary), "--det-only", str(model)],
                            capture_output=True, text=True, timeout=timeout)
    if result.returncode:
        raise ValueError(result.stderr or f"det-only exited {result.returncode}")
    match = re.search(r"^Determinization time \(ns\): (\d+)$", result.stdout, re.MULTILINE)
    if match is None:
        raise ValueError("missing frontend timing; rebuild the determinize executable")
    return int(match.group(1))


def reported_summary(rows):
    # Preserve actual sampling time in raw records; use the sum for all summary
    # statistics, including the SD across replicate times and efficiency ratios.
    return original.summarize([
        {**row, "sampling_seconds": row["sampling_seconds"] +
         (row.get("determinization_ns", 0) / 1e9 if row["subject"] == "determinized" else 0)}
        for row in rows
    ])


def artifacts(rows, metadata, output):
    summary = reported_summary(rows)
    lookup = {(r["benchmark"], r["samples"], r["subject"]): r for r in summary}
    for row in summary:
        det = lookup.get((row["benchmark"], row["samples"], "determinized"))
        row["sampling_time_over_det"] = ratio(row["mean_sampling_seconds"], det["mean_sampling_seconds"]) if det else None
        row["variance_time_product"] = row["estimator_variance"] * row["mean_sampling_seconds"]
        row["variance_time_over_det"] = ratio(row["variance_time_product"],
                                             det["estimator_variance"] * det["mean_sampling_seconds"]) if det else None
    with (output / "summary.csv").open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(summary[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(summary)
    config = metadata["configuration"]
    includes_frontend = config.get("include_determinization_time", False)
    subjects = config.get("methods", LEGACY_SUBJECTS)
    prefix = [
        f"Experiment: {config['label']}. {config['replicates']} independent replicates per method and N; "
        f"{config['warmup']} untimed warmup executions per replicate.",
        "N counts attempted executions. Means exclude rejected executions. " +
        ("Time covers execution and online moments. Determinize additionally includes one RQ1-style "
         "frontend measurement per replicate (parsing, elaboration, inference and mean replacement), "
         "measured separately with --det-only. Startup, file reading and warmup are excluded; "
         "Source and Siren setup remain excluded."
         if includes_frontend else
         "Time covers execution and online moments; startup, parsing, determinization and warmup are excluded."),
        "Time is mean ± sample SD (seconds). Estimator variance is sample variance of replicate means "
        "(denominator R−1), ± approximate SE = variance × sqrt(2/(R−1)), as in the original RQ3. "
        "These are not 95% confidence intervals.",
        "Siren SSI/DS use the existing annotations and independent symbolic-mean contributions. "
        "Siren all-sample rows force every random binding to sample under the same SSI/DS engines; "
        "their contributions are realized scalar returns. These are not separate plain-MC engines. "
        "All methods use hard acceptance/rejection, without resampling. "
        "Same seed integers do not couple random draws. Timings include implementation differences "
        "(compiled Lean versus Python).",
        "Time/Det compares reported time at the same N. (V×time)/Det is a descriptive efficiency index, "
        "not a directly measured equal-time speedup; larger values favor Determinize. "
        "Zero empirical variance is not proof of exactness; zero denominators are n/a.",
    ]
    for full in [False, True]:
        lines = prefix + ["", "| Benchmark | N | Method | Mean estimate | Returned (mean) | Time (s) ± SD | Estimator variance ± SE | Time/Det | (V×time)/Det |",
                          "|---|---:|---|---:|---:|---:|---:|---:|---:|"]
        for model in config["models"]:
            sizes = config["sizes"] if full else [max(config["sizes"])]
            for size in sizes:
                for subject in subjects:
                    row = lookup.get((model, size, subject))
                    if row is None:
                        reason = config.get("unavailable", {}).get(model, {}).get(subject, "no translation")
                        lines.append(f"| {model} | {size} | {LABELS[subject]} | n/a: {reason} | — | — | — | — | — |")
                        continue
                    lines.append(f"| {model} | {size} | {LABELS[subject]} | {fmt(row['mean_estimate'])} | "
                                 f"{fmt(row['mean_returned'])} | {fmt(row['mean_sampling_seconds'])} ± "
                                 f"{fmt(row['sampling_seconds_stdev'])} | {fmt(row['estimator_variance'])} ± "
                                 f"{fmt(row['estimator_variance_se'])} | {fmt(row['sampling_time_over_det'])} | "
                                 f"{fmt(row['variance_time_over_det'])} |")
        filename = "all-sizes.txt" if full else "rebuttal.txt"
        (output / filename).write_text("\n\n".join(lines[:5]) + "\n" + "\n".join(lines[5:]) + "\n")
    # A plain-text Markdown table is deliberately saved as .txt for direct pasting.
    with tempfile.TemporaryDirectory(prefix="rq3-matplotlib-") as cache:
        os.environ.setdefault("MPLCONFIGDIR", cache)
        import matplotlib
        matplotlib.use("Agg")
        import matplotlib.pyplot as plt
        for model in config["models"]:
            fig, axes = plt.subplots(1, 2, figsize=(10, 4), layout="constrained")
            for subject, marker, color in zip(SUBJECTS, ["o", "s", "^", "D", "v", "P"],
                                              ["#2463a6", "#d56a28", "#228833", "#aa3377", "#66aa55", "#cc88aa"]):
                group = sorted((r for r in summary if r["benchmark"] == model and r["subject"] == subject),
                               key=lambda r: r["samples"])
                if not group:
                    continue
                for ax, xkey in zip(axes, ["mean_sampling_seconds", "samples"]):
                    ax.errorbar([r[xkey] for r in group], [r["estimator_variance"] for r in group],
                                yerr=[r["estimator_variance_se"] for r in group],
                                label=LABELS[subject], marker=marker, color=color, capsize=3,
                                linestyle="--" if subject in ALL_SAMPLE else "-")
            variances = [r["estimator_variance"] for r in summary if r["benchmark"] == model]
            positives = [v for v in variances if v > 0]
            for ax, xlabel in zip(axes, ["Mean reported time (s)" if includes_frontend else
                                       "Mean sampling time (s)", "Attempted executions N"]):
                ax.set_xscale("log")
                if all(v > 0 for v in variances):
                    ax.set_yscale("log")
                else:
                    ax.set_yscale("symlog", linthresh=min(positives) / 10 if positives else 1e-12)
                ax.set(xlabel=xlabel, ylabel="Variance of estimated mean")
                ax.grid(True, which="major", alpha=.25)
                ax.legend(fontsize=8)
            fig.suptitle(f"{model} — {config['label']}; R={config['replicates']}")
            for suffix in ["png", "pdf"]:
                fig.savefig(output / f"{model}.{suffix}", dpi=200)
            plt.close(fig)
    print((output / "rebuttal.txt").read_text(), flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--models", nargs="+", default=sorted(p.stem for p in APPROX.glob("*.det")),
                        help="benchmarks (default: every .det file in benchmarks/approx)")
    parser.add_argument("--sizes", nargs="+", type=int, default=list(original.SIZES))
    parser.add_argument("--replicates", type=int, default=50)
    parser.add_argument("--warmup", type=int, default=1000)
    parser.add_argument("--fuel", type=int, default=100000)
    parser.add_argument("--timeout", type=float, default=180, help="seconds per replicate/process")
    parser.add_argument("--binary", type=Path, default=ROOT / "lean/.lake/build/bin/sampling-bench")
    parser.add_argument("--det-binary", type=Path, default=ROOT / "lean/.lake/build/bin/determinize",
                        help="legacy option retained for CLI compatibility; execution-only runs do not invoke it")
    parser.add_argument("--siren-python", type=Path, default=ROOT / "siren/.venv311/bin/python")
    parser.add_argument("--siren-root", type=Path, default=ROOT / "siren")
    parser.add_argument("--output", type=Path, default=ROOT / "results/rq3-siren-det")
    parser.add_argument("--label", default="RQ3")
    parser.add_argument("--methods", nargs="+", choices=SUBJECTS, default=list(SUBJECTS))
    parser.add_argument("--resume", action="store_true")
    parser.add_argument("--plot-only", action="store_true")
    parser.add_argument("--worker", choices=list(SIREN_METHODS), help=argparse.SUPPRESS)
    parser.add_argument("--worker-model", help=argparse.SUPPRESS)
    parser.add_argument("--worker-samples", type=int, help=argparse.SUPPRESS)
    parser.add_argument("--worker-seed", type=int, help=argparse.SUPPRESS)
    args = parser.parse_args()
    if args.worker:
        worker(args)
        return 0
    args.methods = list(dict.fromkeys(["source", "determinized", *args.methods]))
    output = args.output.resolve()
    runs_path, metadata_path = output / "runs.jsonl", output / "experiment.json"
    if args.plot_only:
        metadata = json.loads(metadata_path.read_text())
        if metadata["status"] != "completed":
            parser.error("experiment is incomplete; no publication summary generated")
        artifacts([json.loads(line) for line in runs_path.read_text().splitlines()], metadata, output)
        return 0
    if (args.replicates < 2 or min(args.sizes) < 2 or args.warmup < 0 or args.fuel < 1
            or args.timeout <= 0 or len(set(args.sizes)) != len(args.sizes)
            or len(set(args.models)) != len(args.models)):
        parser.error("need unique models/sizes, >=2 replicates/samples, nonnegative warmup, positive fuel/timeout")
    args.sizes.sort()
    for model in args.models:
        if Path(model).name != model or not (APPROX / f"{model}.det").is_file():
            parser.error(f"unknown benchmark: {model}")
    available = [m for m in args.models if (APPROX / f"{m}.si").exists()]
    available_all_sample = [m for m in available if siren_path(m, "ssi_sample").is_file()]
    args.binary, args.det_binary, args.siren_python, args.siren_root = (p.absolute() for p in
        [args.binary, args.det_binary, args.siren_python, args.siren_root])
    uses_siren = any(s in args.methods for s in SIREN_METHODS)
    if not args.binary.is_file() or (uses_siren and not args.siren_python.is_file()):
        parser.error("need built sampling-bench and an installed Siren Python for selected Siren methods")
    unavailable = {}
    for model in set(args.models) - set(available_all_sample):
        for subject in ALL_SAMPLE:
            unavailable.setdefault(model, {})[subject] = "no all-sample translation"
    expected = list(trials(args.models, args.sizes, args.replicates, available,
                           args.methods, available_all_sample))
    if max(r["seed"] + r["samples"] for r in expected) >= 2**64 - args.warmup:
        parser.error("measured and warmup seed ranges overlap or overflow")
    paths = [Path(__file__).resolve(), HERE / "compare_rq2.py", Path(original.__file__),
             args.binary, ROOT / "lean/Main.lean", ROOT / "lean/SamplingBench.lean"]
    paths += [APPROX / f"{m}.det" for m in args.models] + [APPROX / f"{m}.si" for m in available]
    paths += [siren_path(m, "ssi_sample") for m in available_all_sample
              if any(s in args.methods for s in ALL_SAMPLE)]
    paths += sorted((args.siren_root / "siren").rglob("*.py")) if uses_siren else []
    environment = subprocess.check_output(
        [str(args.siren_python), "-B", "-c", "import sys,importlib.metadata as m,json; "
         "print(json.dumps({'python':sys.version,'packages':{n:m.version(n) "
         "for n in ['numpy','scipy','lark']}}))"], text=True) if uses_siren else "null"
    config = dict(models=args.models, sizes=args.sizes, replicates=args.replicates,
                  warmup=args.warmup, fuel=args.fuel, timeout=args.timeout, label=args.label,
                  available_siren=available, hashes=fingerprints(paths),
                  available_siren_all_sample=available_all_sample,
                  siren_variants={s: "all-sample annotations" if s in ALL_SAMPLE else "existing annotations"
                                  for s in SIREN_METHODS if s in args.methods},
                  methods=args.methods, unavailable=unavailable,
                  siren_environment=json.loads(environment), python=sys.version,
                  subject_order="rotate methods by replicate", seed_policy="disjoint blocks, same integers per method",
                  timing="execution plus online moments for all methods; excludes ALL setup, compilation, determinization, process startup, file reading, warmup and output",
                  include_determinization_time=False,
                  binary=str(args.binary), det_binary=str(args.det_binary), siren_python=str(args.siren_python))
    machine = dict(platform=platform.platform(), architecture=platform.machine(), processor=platform.processor())
    output.mkdir(parents=True, exist_ok=True)
    if args.resume:
        metadata = json.loads(metadata_path.read_text())
        if config != metadata["configuration"] or machine != metadata["machine"]:
            parser.error("resume configuration, source hashes or machine differs")
        rows = [json.loads(line) for line in runs_path.read_text().splitlines()]
        if any(r["status"] != "completed" for r in rows):
            parser.error("saved trial failed; choose a new output directory")
    else:
        if runs_path.exists() or metadata_path.exists():
            parser.error("output already contains an experiment; use --resume or a new directory")
        rows = []
        metadata = dict(configuration=config, machine=machine, status="running",
                        started_at=datetime.now(timezone.utc).isoformat(), command=sys.argv)
    completed = {original.key(r) for r in rows}
    if len(completed) != len(rows) or not completed <= {original.key(t) for t in expected}:
        parser.error("duplicate or unexpected saved trials")
    metadata["status"] = "running"
    save_json(metadata_path, metadata)
    print(f"{len(expected)} sequential trials; missing Siren translations: {sorted(set(args.models)-set(available))}", flush=True)
    with runs_path.open("a") as stream:
        for trial in expected:
            if original.key(trial) in completed:
                continue
            if trial["subject"] in ["source", "determinized"]:
                command = [str(args.binary), str(APPROX / f"{trial['benchmark']}.det"), trial["subject"],
                           str(trial["samples"]), str(trial["seed"]), str(args.fuel), str(args.warmup)]
            else:
                command = [str(args.siren_python), "-B", str(Path(__file__).resolve()),
                           "--worker", trial["subject"], "--worker-model", trial["benchmark"],
                           "--worker-samples", str(trial["samples"]), "--worker-seed", str(trial["seed"]),
                           "--warmup", str(args.warmup), "--siren-root", str(args.siren_root)]
            row = {**trial, "status": "failed"}
            try:
                process = subprocess.run(command, capture_output=True, text=True, timeout=args.timeout,
                                         env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"})
                row.update(returncode=process.returncode, stderr=process.stderr)
                if process.returncode:
                    raise ValueError(process.stderr or f"exit {process.returncode}")
                measured = json.loads(process.stdout)
                row.update(original.validate_measurement(measured, trial["samples"]))
                row["reported_seconds"] = row["sampling_seconds"] + row.get("determinization_ns", 0) / 1e9
                row["status"] = "completed"
            except Exception as error:
                row["error"] = str(error)
                stream.write(json.dumps(row, allow_nan=False) + "\n")
                stream.flush()
                metadata.update(status="failed", error=str(error), failed_trial=trial)
                save_json(metadata_path, metadata)
                print(f"ERROR {original.key(trial)}: {error}", file=sys.stderr, flush=True)
                return 1
            stream.write(json.dumps(row, allow_nan=False) + "\n")
            stream.flush()
            rows.append(row)
            if len(rows) % 10 == 0:
                print(f"{len(rows)}/{len(expected)}: {trial['benchmark']} N={trial['samples']} "
                      f"replicate={trial['replicate']+1}", flush=True)
    metadata.update(status="completed", finished_at=datetime.now(timezone.utc).isoformat(), completed_trials=len(rows))
    save_json(metadata_path, metadata)
    artifacts(rows, metadata, output)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
