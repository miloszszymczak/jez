#!/usr/bin/env python3
"""Measures jez. Needs sbt, clang, and for the first form javac and java.

run.py [NAME...]    compares programs with the same ones in Java, or all without names
run.py --kernels    compares one loop: C, written by hand, a chain in one loop, one without
                    that step of the compiler, and a lazy one
run.py --builds     how long the compiler takes, and how large its programs are

Every program runs 40 rounds and says how long each took, without printing. The first
round shows a cold start. For the others, the second half counts, when the JVM is warmed
up. What is left of the whole time is for starting and ending the program. The versions
take turns, so that a computer that gets warm or busy slows down all of them, and each
run has to print the same results. With --raw FILE, all samples go to a file.
"""

import argparse
import json
import os
import platform
import statistics
import subprocess
import sys
import tempfile
import time

PROGRAMS = {
    "trees": "Trees",
    "chain": "Chains",
    "pipelines": "Pipelines",
    "balanced": "Balanced",
    "planets": "Planets",
    "steps": "Steps",
    "shapes": "Shapes",
    "functions": "Functions",
    "sieve": "Sieve",
    "matrix": "Matrix",
    "words": "Words",
    "numbers": "Numbers",
    "tables": "Tables",
    "sorting": "Sorting",
    "queues": "Queues",
    "results": "Results",
    "datasets": "Datasets",
    "sorted": "Sorted",
    "counters": "Counters",
    "multimaps": "Multimaps",
    "bimaps": "Bimaps",
    "deques": "Deques",
    "orderedmaps": "Orderedmaps",
    "keyedqueues": "Keyedqueues",
    "lrucaches": "Lrucaches",
    "disjointsets": "Disjointsets",
    "rangesets": "Rangesets",
    "rangemaps": "Rangemaps",
    "intervals": "Intervals",
    "bitsets": "Bitsets",
    "prefixes": "Prefixes",
    "graphs": "Graphs",
}
REPEATS = 5
HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)


def output(*command, **options):
    return subprocess.run(command, capture_output=True, text=True, check=True, **options).stdout


def surroundings():
    """What a result depends on besides the programs."""
    def first(*command):
        try:
            found = subprocess.run(command, capture_output=True, text=True)
            return (found.stdout + found.stderr).strip().splitlines()[0]
        except (OSError, IndexError):
            return "?"

    processor = first("sysctl", "-n", "machdep.cpu.brand_string") if sys.platform == "darwin" else platform.processor()
    return {
        "processor": processor or platform.machine(),
        "cores": os.cpu_count(),
        "workers": os.environ.get("JEZ_WORKERS", "one for each core"),
        "load": round(os.getloadavg()[0], 1),
        "system": platform.platform(),
        "clang": first("clang", "--version"),
        "java": first("java", "-version"),
        "commit": first("git", "-C", ROOT, "describe", "--always", "--dirty"),
    }


class Compiler:
    """The compiler of this repository, installed in a folder of its own."""

    def __init__(self, folder):
        output("sbt", "-batch", f"install {folder}", cwd=ROOT)
        self.command = os.path.join(folder, "bin", "jez")

    def build(self, source, folder, *options, without=""):
        environment = {**os.environ, "JEZ_WITHOUT": without} if without else None
        subprocess.run([self.command, "build", *options, source], cwd=folder, env=environment, check=True)
        return os.path.join(folder, os.path.basename(source).removesuffix(".jez"))


def measure(command):
    before = os.times()
    start = time.perf_counter()
    lines = output(*command).splitlines()
    wall = (time.perf_counter() - start) * 1000
    after = os.times()
    rounds = next([int(word) / 1e6 for word in line.split()[1:]] for line in lines if line.startswith("times "))
    return {
        "rounds": rounds,
        "around": wall - sum(rounds),
        "processor": after.children_user - before.children_user + after.children_system - before.children_system,
        "results": [line for line in lines if not line.startswith("times ")],
    }


def compare(versions, name):
    """Runs all versions in turns. Returns the samples of each."""
    found = {version: [] for version in versions}
    for turn in range(REPEATS):
        order = list(versions.items())
        for version, command in order if turn % 2 == 0 else reversed(order):
            found[version].append(measure(command))
    results = [run["results"] for runs in found.values() for run in runs]
    if any(one != results[0] for one in results):
        sys.exit(f"{name}: the versions or the runs print different results")
    return found


def steady(runs):
    """The median of the warmed up rounds, and how far those in the middle half are apart, in percent."""
    times = [one for run in runs for one in run["rounds"][len(run["rounds"]) // 2:]]
    low, middle, high = statistics.quantiles(times, n=4)
    return middle, (high - low) / middle * 100


def row(name, runs, reference):
    middle, spread = steady(runs)
    first = statistics.median(run["rounds"][0] for run in runs)
    around = statistics.median(run["around"] for run in runs)
    processor = statistics.median(run["processor"] for run in runs)
    print(f"{name:24}{middle:>9.2f} ms{spread:>6.0f}%{first:>10.2f} ms{around:>9.0f} ms{processor:>9.2f} s{reference / middle:>9.2f}x")


HEADER = f"{'':24}{'round':>12}{'spread':>7}{'first':>13}{'start':>12}{'processor':>11}{'speed':>10}"


def against_java(compiler, folder, names):
    sources = [os.path.join(HERE, f"{PROGRAMS[name]}.java") for name in names]
    subprocess.run(["javac", "-d", folder, os.path.join(HERE, "Rounds.java"), *sources], check=True)
    print(HEADER)
    samples = {}
    for name in names:
        program = compiler.build(os.path.join(HERE, f"{name}.jez"), folder, "--release")
        samples[name] = compare({"jez": [program], "Java": ["java", "-cp", folder, PROGRAMS[name]]}, name)
        java = steady(samples[name]["Java"])[0]
        for version, runs in samples[name].items():
            row(f"{name}, {version}", runs, java)
    return samples


def kernels(compiler, folder):
    subprocess.run(["clang", "-O2", "-o", os.path.join(folder, "c"), os.path.join(HERE, "steps.c")], check=True)
    versions = {"C": [os.path.join(folder, "c")]}
    for version, name, without in [("by hand", "hand", ""), ("chain", "eager", ""), ("chain without fusion", "eager", "fusion"), ("lazy chain", "lazy", "")]:
        inside = os.path.join(folder, version.replace(" ", "-"))
        os.mkdir(inside)
        versions[version] = [compiler.build(os.path.join(HERE, f"steps_{name}.jez"), inside, "--release", without=without)]
    samples = compare(versions, "kernels")
    print(HEADER)
    for version, runs in samples.items():
        row(version, runs, steady(samples["C"])[0])
    return samples


def builds(compiler, folder):
    """The first build of a kind also compiles the runtime, which the compiler then keeps."""
    print(f"{'':24}{'development':>14}{'release':>12}{'size':>12}")
    samples = {}
    for name in ["numbers", "trees", "graphs", "datasets"]:
        source = os.path.join(HERE, f"{name}.jez")
        times = {}
        for options in [(), ("--release",)]:
            for _ in range(REPEATS):
                start = time.perf_counter()
                program = compiler.build(source, folder, *options)
                times.setdefault(options, []).append((time.perf_counter() - start) * 1000)
        size = os.path.getsize(program)
        samples[name] = {"development": times[()], "release": times[("--release",)], "bytes": size}
        print(f"{name:24}{statistics.median(times[()]):>11.0f} ms{statistics.median(times[('--release',)]):>9.0f} ms{size / 1024:>9.0f} KB")
    return samples


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("names", nargs="*", choices=[*PROGRAMS, []], metavar="NAME")
    parser.add_argument("--kernels", action="store_true")
    parser.add_argument("--builds", action="store_true")
    parser.add_argument("--raw", metavar="FILE")
    options = parser.parse_args()
    around = surroundings()
    print(", ".join(f"{name}: {value}" for name, value in around.items()), end="\n\n")
    with tempfile.TemporaryDirectory() as folder, tempfile.TemporaryDirectory() as installed:
        compiler = Compiler(installed)
        if options.kernels:
            samples = kernels(compiler, folder)
        elif options.builds:
            samples = builds(compiler, folder)
        else:
            samples = against_java(compiler, folder, options.names or list(PROGRAMS))
    if options.raw:
        with open(options.raw, "w") as file:
            json.dump({"surroundings": around, "samples": samples}, file)


if __name__ == "__main__":
    main()
