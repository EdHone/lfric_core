"""
Utility functions for the LFRic launcher.
"""

import subprocess


def get_threads_per_core():
    """Get the number of threads per CPU core using lscpu."""

    try:
        result = subprocess.run(["lscpu"], capture_output=True, text=True)
        for line in result.stdout.splitlines():
            if "Thread(s) per core:" in line:
                return int(line.split()[-1])
    except Exception as e:
        print(f"get_threads_per_core: Error getting CPU info: {e}")
    return 1


def get_mpiexec_options(options: list[str]) -> dict[str, bool]:
    """Get the available MPI exec options."""

    try:
        subprocess.run(["which", "mpiexec"], check=True, capture_output=True, text=True)
    except Exception as e:
        print(f"WARNING: get_mpiexec_options: Error finding mpiexec: {e}")
        return {opt: False for opt in options}

    try:
        result = subprocess.run(["mpiexec", "--help"], capture_output=True, text=True)
    except Exception as e:
        print(f"get_mpiexec_options: Error getting MPI exec options: {e}")

    option_availability = {}
    for opt in options:
        option_availability[opt] = (opt in result.stdout or opt in result.stderr)
    return option_availability
