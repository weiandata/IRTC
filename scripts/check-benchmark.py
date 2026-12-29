"""Exercise the OS reader and verify the quick benchmark's output contract."""
import csv
import math
from pathlib import Path
import subprocess
import sys
import tempfile


def check_results(path):
    with (path / "runs.csv").open(newline="", encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    with (path / "medians.csv").open(newline="", encoding="utf-8") as stream:
        medians = list(csv.DictReader(stream))
    assert len(medians) == 4 and len(rows) >= 4 and len(rows) % 4 == 0
    for rep in range(1, len(rows) // 4 + 1):
        current = [r for r in rows if int(r["repetition"]) == rep]
        assert len(current) == 4
        assert {(r["requested_engine"], r["threads_configured"]) for r in current} == {
            ("grid", "1"), ("streaming", "1"), ("streaming", "2"), ("auto", "1")
        }
        for r in current:
            assert r["mode"] == "convergence" and r["converged"] == "TRUE"
            assert r["fast"] == "FALSE" and int(r["iterations"]) > 0
            assert r["engine"] in ("grid", "streaming")
            assert r["threads_requested"] == r["threads_configured"]
            assert int(r["nodes"]) == 441 and int(r["input_patterns"]) == 1
            assert float(r["peak_bytes"]) > 0 and float(r["elapsed_s"]) > 0
            assert math.isclose(float(r["peak_mib"]), float(r["peak_bytes"]) / 2**20)
            assert max(float(v) for k, v in r.items() if k.startswith("diff_")) <= 1e-6
        # A separate comparison across the two algorithms, at convergence.
        dev = [float(r["deviance"]) for r in current]
        assert all(map(math.isfinite, dev)) and max(dev) - min(dev) < .01


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as folder:
        dest = Path(folder) / "peak bytes"
        cmd = [sys.executable, "scripts/benchmark.py", str(dest), sys.executable, "-c"]
        failure = subprocess.run(cmd + ["raise SystemExit(7)"], capture_output=True)
        assert failure.returncode != 0 and not dest.exists()
        subprocess.run(cmd + ["x = bytearray(16 * 1024**2)"], check=True)
        assert int(dest.read_text()) >= 16 * 1024**2
    if len(sys.argv) == 2:
        check_results(Path(sys.argv[1]))
    print("PASS isolated worker checks")
