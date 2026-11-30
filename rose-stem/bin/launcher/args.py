"""
Sets up and parses command line arguments for the LFRic launcher
"""

import argparse


def get_launcher_args() -> argparse.Namespace:
    """Returns an set of parsed command line arguments for the LFRic launcher."""
    parser = argparse.ArgumentParser(prog="lfric-launch")
    parser.add_argument(
        "-n",
        "--compute_ranks",
        help="Number of MPI ranks used by the LFRic application",
        type=int,
        default=1,
    )
    parser.add_argument(
        "-d",
        "--depth_factor",
        help="Additional factor applied to model CPU depth - useful if extra memory is needed. "
             "This is applied on top of any threading configuration.",
        type=int,
        default=1
    )
    parser.add_argument(
        "-xp",
        "--xios_ranks",
        help="Number of MPI ranks used by the XIOS servers",
        type=int,
        default=0,
    )
    parser.add_argument(
        "-xn",
        "--xios_nodes",
        help="Number of nodes used by the XIOS servers",
        type=int,
        default=None,
    )
    parser.add_argument(
        "--io_server_placement",
        help="How to place IO servers",
        choices=["separate", "interleaved"],
        default="separate",
    )
    parser.add_argument(
        "lfric_executable", help="Path to the LFRic executable", type=str, default=None
    )
    parser.add_argument(
        "lfric_config",
        help="Path to the LFRic configuration file",
        type=str,
        default=None,
    )

    launcher_args = parser.parse_args()

    return launcher_args
