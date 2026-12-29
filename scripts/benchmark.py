"""Run one isolated worker and report OS peak resident memory in bytes."""
import os
import subprocess
import sys


def peak_bytes(command):
    if sys.platform == "win32":
        # Keep the process handle alive until the kernel counters are read.
        import ctypes
        from ctypes import wintypes

        class Counters(ctypes.Structure):
            _fields_ = [("size", wintypes.DWORD), ("faults", wintypes.DWORD)] + [
                (field, ctypes.c_size_t) for field in (
                    "peak", "working_set", "peak_paged", "paged",
                    "peak_nonpaged", "nonpaged", "pagefile", "peak_pagefile"
                )
            ]

        counter = Counters()
        counter.size = ctypes.sizeof(counter)
        get_memory = ctypes.WinDLL("psapi", use_last_error=True).GetProcessMemoryInfo
        get_memory.argtypes = [wintypes.HANDLE, ctypes.POINTER(Counters), wintypes.DWORD]
        with subprocess.Popen(command) as child:
            if child.wait():
                raise RuntimeError("R worker failed")
            if not get_memory(int(child._handle), ctypes.byref(counter), counter.size):
                raise ctypes.WinError(ctypes.get_last_error())
            return counter.peak
    if sys.platform not in ("darwin", "linux"):
        raise RuntimeError("Peak RSS requires macOS, Linux or Windows")
    pid = os.posix_spawnp(command[0], command, os.environ)
    _, state, usage = os.wait4(pid, 0)
    if state:
        raise RuntimeError(f"R worker failed (wait status {state})")
    return usage.ru_maxrss * (1 if sys.platform == "darwin" else 1024)


if __name__ == "__main__":
    result = peak_bytes(sys.argv[2:])
    if result <= 0:
        raise RuntimeError("No process peak measurement")
    with open(sys.argv[1], "x", encoding="ascii") as stream:
        stream.write(f"{result}\n")
