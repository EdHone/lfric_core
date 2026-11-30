"""Entry point for the LFRic launcher command line interface."""

from launchers import get_launcher  # type: ignore
from args import get_launcher_args  # type: ignore


def run():
    """Run the LFRic launcher."""
    launcher_args = get_launcher_args()
    launcher = get_launcher(launcher_args)
    launcher.show()


if __name__ == "__main__":
    run()
