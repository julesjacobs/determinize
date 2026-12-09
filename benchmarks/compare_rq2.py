#!/usr/bin/env python3
"""Compare RQ2 output/contribution variance, not variance of batch means.

Build once: (cd lean && lake build sampling-bench)
Run: python3 benchmarks/compare_rq2.py --samples 50000
Quick check: python3 benchmarks/compare_rq2.py noisy-product hmm --samples 1000

Siren runs in its existing environment; no Siren files are edited. Each fresh
particle is evaluated independently, without resampling or batch averaging.
Its symbolic mean is the numeric contribution whose empirical variance is
measured. This is NOT the posterior/predictive variance of its symbolic output.
Only unweighted programs and hard conditioning (log weights 0/-inf) are
supported. Soft weights or resampling require a different comparison.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import os
from pathlib import Path
import struct
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
APPROX = HERE / "approx"


class Moments:
    """Same Welford accumulation and denominator K as Determinize's CLI."""

    def __init__(self):
        self.count = 0
        self.mean = 0.0
        self.m2 = 0.0

    def add(self, value):
        if not math.isfinite(value):
            raise ValueError("non-finite Siren contribution")
        self.count += 1
        delta = value - self.mean
        self.mean += delta / self.count
        self.m2 += delta * (value - self.mean)

    def summary(self, requested, rejected):
        if self.count == 0:
            raise ValueError("no accepted executions; cannot estimate variance")
        variance = max(0.0, self.m2 / self.count)
        if not all(map(math.isfinite, [self.mean, self.m2, variance])):
            raise ValueError("non-finite moments")
        return dict(requested=requested, returned=self.count, rejected=rejected,
                    mean=self.mean, variance=variance)


def siren_summary(path, method, samples, seed, siren_root):
    # This function runs only in the Siren Python subprocess. Disable bytecode
    # before importing the checkout so even cache writes stay out of siren/.
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(siren_root))
    sys.setrecursionlimit(5000)  # Match the Siren CLI, do not hide stack failures.
    from siren import parser
    from siren.evaluate import SMC
    from siren.inference import SSIState, DSState
    from siren.inference.interface import Particle

    program = parser.parse_program(path.read_text())
    functions = {f.name: f for f in program.functions}
    state_type = {"ssi": SSIState, "ds": DSState}[method]
    handler = SMC()
    moments = Moments()
    rejected = 0
    for i in range(samples):
        # Unlike Siren CLI's shared particle seed, every execution gets a
        # distinct seed. Matching numeric seeds across languages is not CRN.
        state = state_type(handler.value(), seed=seed + i)
        particle = Particle(program.main, state)
        try:
            particle = handler.evaluate_particle(particle, functions, str(path.parent))
            if not particle.finished:
                raise ValueError("resample() is unsupported by this IID RQ2 protocol")
            if particle.score == -math.inf:
                rejected += 1
                continue
            if particle.score != 0.0:
                raise ValueError("soft/nonfinite observation weight; expected 0 or -inf")
            moments.add(float(particle.state.mean(particle.final_expr)))
        except Exception as error:
            raise RuntimeError(f"execution {i}, seed {seed+i}: {error}") from error
    return moments.summary(samples, rejected)


def variance_factor(source, target):
    if target == 0:
        return "inf" if source > 0 else None  # 0/0 is not evidence of reduction.
    return source / target


def run_json(command, timeout):
    result = subprocess.run(command, capture_output=True, text=True, timeout=timeout,
                            env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"})
    if result.returncode:
        raise RuntimeError(result.stderr.strip() or result.stdout.strip())
    return json.loads(result.stdout)


def det_summary(args, path, subject):
    result = run_json([str(args.det_binary), str(path), subject, str(args.samples),
                       str(args.seed), str(args.fuel), "0"], args.timeout)
    k = result["returned"]
    if (result["failed"] or result["requested"] != args.samples
            or k + result["rejected"] != args.samples or k == 0):
        raise ValueError(f"invalid Determinize execution counts: {result}")
    decode = lambda bits: struct.unpack(">d", int(bits).to_bytes(8, "big"))[0]
    mean, m2 = decode(result["mean_bits"]), decode(result["m2_bits"])
    if not all(map(math.isfinite, [mean, m2])):
        raise ValueError("non-finite Determinize moments")
    return dict(requested=args.samples, returned=k, rejected=result["rejected"],
                mean=mean, variance=max(0.0, m2 / k))


def number(value):
    if value is None:
        return "n/a"
    if isinstance(value, str):
        return value
    return f"{value:.7g}"


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    p = argparse.ArgumentParser(description=__doc__,
                                formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("benchmarks", nargs="*", help="benchmark stems; default: all .det files")
    p.add_argument("--samples", type=int, default=50000, help="attempted executions per method")
    p.add_argument("--seed", type=int, default=42)
    p.add_argument("--fuel", type=int, default=100000)
    p.add_argument("--timeout", type=float, default=180, help="seconds per method (default: 180)")
    p.add_argument("--det-binary", type=Path, default=ROOT / "lean/.lake/build/bin/sampling-bench")
    p.add_argument("--siren-python", type=Path, default=ROOT / "siren/.venv311/bin/python")
    p.add_argument("--siren-root", type=Path, default=ROOT / "siren")
    p.add_argument("--json", type=Path, help="save configuration, hashes, full-precision results and errors")
    p.add_argument("--methods", nargs="+", choices=["source", "det", "ssi", "ds"],
                   default=["source", "det", "ssi", "ds"])
    p.add_argument("--worker", choices=["ssi", "ds"], help=argparse.SUPPRESS)
    args = p.parse_args()
    if args.samples < 1 or args.seed < 0 or args.seed + args.samples > 2**64:
        p.error("samples must be positive and the seed range must fit unsigned 64 bits")
    if args.fuel < 1 or args.timeout <= 0:
        p.error("fuel and timeout must be positive")
    if args.worker:
        print(json.dumps(siren_summary(Path(args.benchmarks[0]), args.worker,
                                      args.samples, args.seed, args.siren_root), allow_nan=False))
        return 0
    args.methods = list(dict.fromkeys(["source", *args.methods]))
    # Make subprocess paths independent of the caller's working directory.
    for name in ["det_binary", "siren_python", "siren_root"]:
        setattr(args, name, getattr(args, name).absolute())
    if not args.det_binary.is_file():
        p.error("sampling-bench missing; run: (cd lean && lake build sampling-bench)")
    if any(m in args.methods for m in ["ssi", "ds"]) and not args.siren_python.is_file():
        p.error("Siren Python missing; provide --siren-python PATH")
    names = args.benchmarks or [f.stem for f in sorted(APPROX.glob("*.det"))]
    for name in names:
        if Path(name).name != name or not (APPROX / f"{name}.det").is_file():
            p.error(f"unknown benchmark stem: {name}")
    report = dict(samples=args.samples, seed=args.seed, fuel=args.fuel,
                  denominator="returned K (ddof=0)",
                  siren_quantity="per-independent-execution symbolic expected return",
                  methods=args.methods,
                  baseline="original .det output variance", resampling=False,
                  det_binary=str(args.det_binary), det_binary_sha256=digest(args.det_binary),
                  siren_python=str(args.siren_python), siren_root=str(args.siren_root),
                  script_sha256=digest(Path(__file__)), results=[])
    print(f"RQ2: {args.samples:,} attempts/method; variance = M2/K among accepted executions.")
    print("Siren: variance of individual symbolic-mean contributions, NOT posterior variance.")
    print("VRF = original .det variance / method variance; no particle averaging or resampling.")
    print("Manual .si annotations retained. n/a VRF means unavailable or empirical 0/0.\n")
    print(f"{'Benchmark':<29} {'Method':<15} {'Returned/N':>15} {'Rejected':>9} {'Mean':>13} {'Variance':>13} {'VRF':>11}", flush=True)
    failed = False
    for name in names:
        path = APPROX / f"{name}.det"
        si = path.with_suffix(".si")
        row = dict(benchmark=name, det_sha256=digest(path),
                   si_sha256=digest(si) if si.exists() else None, methods={})
        for method in args.methods:
            try:
                if method in ["source", "det"]:
                    summary = det_summary(args, path, "source" if method == "source" else "determinized")
                elif not si.exists():
                    row["methods"][method] = dict(status="unavailable", reason="no .si translation")
                    print(f"{name:<29} {method.upper():<9} {'n/a (no .si translation)':>40}", flush=True)
                    continue
                else:
                    summary = run_json([str(args.siren_python), "-B", str(Path(__file__).resolve()),
                                        str(si), "--worker", method, "--samples", str(args.samples),
                                        "--seed", str(args.seed), "--siren-root", str(args.siren_root)], args.timeout)
                baseline = (summary["variance"] if method == "source" else
                            row["methods"].get("source", {}).get("variance"))
                factor = variance_factor(baseline, summary["variance"]) if baseline is not None else None
                summary.update(status="completed", variance_reduction_factor=factor)
                row["methods"][method] = summary
                count = f"{summary['returned']}/{summary['requested']}"
                print(f"{name:<29} {method.upper():<15} {count:>15} {summary['rejected']:>9} "
                      f"{number(summary['mean']):>13} {number(summary['variance']):>13} {number(factor):>11}", flush=True)
            except (RuntimeError, ValueError, OSError, subprocess.TimeoutExpired) as error:
                failed = True
                row["methods"][method] = dict(status="failed", error=str(error))
                print(f"{name:<29} {method.upper():<9} ERROR: {error}", flush=True)
        report["results"].append(row)
    if args.json:
        args.json.parent.mkdir(parents=True, exist_ok=True)
        args.json.write_text(json.dumps(report, indent=2, allow_nan=False) + "\n")
        print(f"\nSaved {args.json}")
    return int(failed)


if __name__ == "__main__":
    raise SystemExit(main())
