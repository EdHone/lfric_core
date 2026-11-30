"""
The core functionality of the LFRic launcher, contained within an hierarchical
series of classes.
"""

from abc import ABC
from argparse import Namespace
from math import ceil, log2
import os
from pathlib import Path
import sys

sys.path.append(str(Path(__file__).parent))
from utils import get_mpiexec_options, get_threads_per_core # noqa : E402 # type: ignore


class LfricLauncher(ABC):
    """Base class for LFRic launchers. Launches LFRic applications in serial."""

    def __init__(self, args: Namespace):
        self.lfric_command: str
        self.command: str

        self.lfric_command = f"{args.lfric_executable} {args.lfric_config}"
        self.command = self.lfric_command

    def show(self):
        """Print the command to be executed."""
        print(self.command)


class LfricMpiLauncher(LfricLauncher):
    """LFRic launcher implementation for execution as an MPI application."""

    def __init__(self, args: Namespace):
        super().__init__(args)
        self.compute_ranks: int
        self.compute_nodes: int
        self.cpus_per_node: int
        self.depth_val: int
        self.lfric_ppn: int
        self.mpi_command: str
        self.option_enabled: dict[str, bool]

        self.compute_ranks = args.compute_ranks
        if "CORES_PER_NODE" in os.environ:
            self.cpus_per_node = int(os.environ["CORES_PER_NODE"])
        else:
            self.cpus_per_node = os.cpu_count() // get_threads_per_core()

        # Get threading config from environment variables
        if "OMP_NUM_THREADS" in os.environ:  # number of OpenMP threads per rank
            omp_threads = int(os.environ["OMP_NUM_THREADS"])
        else:
            # Default to 1 OpenMP thread per rank if not specified
            omp_threads = 1

        if "HYPERTHREADS" in os.environ:  # Number of hyperthreads to use per physical core
            hyperthreads = int(os.environ["HYPERTHREADS"])
        else:
            hyperthreads = 1

        # Calculate the total depth value and ensure it is a power of 2 for cache coherence
        thread_cpu_depth = ceil(omp_threads / hyperthreads)
        self.depth_val = 2 ** int(log2(args.depth_factor * thread_cpu_depth))

        # Determine number of model processes per node
        if int(self.compute_ranks * self.depth_val) >= self.cpus_per_node:
            self.lfric_ppn = int(self.cpus_per_node / self.depth_val)
        else:
            self.lfric_ppn = self.compute_ranks

        self.compute_nodes = ceil(self.compute_ranks / self.lfric_ppn)

        self.mpi_command = f"mpiexec -n {self.compute_ranks} --ppn {self.lfric_ppn}"

        # Add optional MPI exec options based on availability
        self.option_enabled = get_mpiexec_options(["--cpu-bind", "--line-buffer", "--label", "--prepend-rank"])
        if self.option_enabled["--line-buffer"]:
            self.mpi_command += " --line-buffer"
        if self.option_enabled["--label"]:
            self.mpi_command += " --label"
        if self.option_enabled["--prepend-rank"]:
            self.mpi_command += " --prepend-rank"
        if self.option_enabled["--cpu-bind"]:
            self.mpi_command += f" --cpu-bind=depth --depth {self.depth_val}"

        self.command = f"{self.mpi_command} {self.lfric_command}"


class LfricXiosLauncher(LfricMpiLauncher):
    """LFRic launcher implementation for execution as an MPI application with XIOS servers."""

    def __init__(self, args: Namespace):
        super().__init__(args)
        self.xios_ranks: int
        self.xios_nodes: int
        self.xios_ppn: int
        self.xios_depth: int
        self.xios_exec: str
        self.xios_command: str
        self.server_placement: str

        if os.environ.get("XIOS_EXEC"):
            self.xios_exec = os.environ["XIOS_EXEC"]
        else:
            self.xios_exec = "xios_server.exe"

        if args.xios_ranks is None or args.xios_ranks <= 0:
            raise ValueError("Number of XIOS ranks must be a positive integer.")
        self.xios_ranks = int(args.xios_ranks)

        if args.xios_nodes is not None:
            # Handle specified behaviour
            if args.xios_nodes < 0:
                raise ValueError("Number of XIOS nodes must be a non-negative integer.")
            elif args.xios_nodes == 0:
                self.server_placement = "interleaved"
                self.xios_nodes = self.compute_nodes
            else:
                self.server_placement = "separate"
                self.xios_nodes = int(args.xios_nodes)

            self.xios_ppn = int(ceil(self.xios_ranks / self.xios_nodes))

        else:
            # If the number of XIOS nodes is not specified, calculate a default value based on the
            # number of XIOS ranks and the number of CPUs per node.
            self.xios_ppn = min(self.cpus_per_node, self.xios_ranks)
            self.xios_nodes = int(ceil(self.xios_ranks / self.xios_ppn))
            self.server_placement = "separate"

        # Set depth to a factor of 2 to maintain cache coherence
        total_available_xios_cores = self.xios_nodes * self.cpus_per_node
        self.xios_depth = 2 ** int(log2(total_available_xios_cores / self.xios_ranks))

        if self.xios_ranks > total_available_xios_cores:
            raise ValueError(
                f"Number of XIOS ranks {self.xios_ranks} exceeds the total number of available "
                f"CPU cores {total_available_xios_cores} for XIOS."
            )

        if self.server_placement == "interleaved":
            raise NotImplementedError("Interleaved IO server placement is not yet implemented.")

        self.xios_command = f"-n {self.xios_ranks} --ppn {self.xios_ppn}"
        if self.option_enabled["--cpu-bind"]:
            self.xios_command += f" --cpu-bind=depth --depth {self.xios_depth}"
        self.command = f"{self.mpi_command} {self.lfric_command} : {self.xios_command} {self.xios_exec}"


def get_launcher(launcher_args) -> LfricLauncher:
    """Factory function to return an appropriate LFRic launcher instance."""

    # Parse number of compute ranks
    if launcher_args.compute_ranks <= 0:
        raise ValueError("Number of compute ranks must be a positive integer.")
    elif launcher_args.compute_ranks == 1:
        launcher = LfricLauncher(launcher_args)
    elif launcher_args.xios_ranks > 0:
        launcher = LfricXiosLauncher(launcher_args)
    else:
        launcher = LfricMpiLauncher(launcher_args)

    return launcher
