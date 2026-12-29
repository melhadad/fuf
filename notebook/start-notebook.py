"""Starts a Jupyter notebook for FUF and SURGE. Requires Python 3.9 or later.

The first run downloads Jupyter into the folder "jupyter" next to this file.
Nothing is installed elsewhere. To uninstall, delete the folder.

Copyright (c) 1987-2027 Michael Elhadad. Released under the MIT License.
"""
import json
import os
import subprocess
import sys
import venv
from pathlib import Path

HERE = Path(__file__).resolve().parent
WINDOWS = os.name == "nt"
PACKAGES = ["jupyterlab>=4,<5", "ipykernel>=6,<8"]


def install_kernel(prefix, python, program):
    """Tell the Jupyter in the folder prefix how to start SURGE."""
    folder = Path(prefix) / "share" / "jupyter" / "kernels" / "surge"
    folder.mkdir(parents=True, exist_ok=True)
    (folder / "kernel.json").write_text(json.dumps({
        "argv": [str(python), str(HERE / "surge_kernel.py"), "-f", "{connection_file}"],
        "display_name": "FUF and SURGE",
        "language": "common-lisp",
        "env": {"SURGE_PROGRAM": str(program)},
    }, indent=1), encoding="utf-8")


def main():
    if sys.version_info < (3, 9):
        sys.exit("Python 3.9 or later is required. See https://www.python.org/downloads/")
    if sys.argv[1:2] == ["--install-kernel"]:       # used by the Dockerfile
        return install_kernel(sys.prefix, sys.executable, sys.argv[2])
    program = HERE / ("surge.exe" if WINDOWS else "surge")
    if not program.exists():
        sys.exit(f"Cannot find {program}")
    home = HERE / "jupyter"
    python = home / ("Scripts/python.exe" if WINDOWS else "bin/python")
    ready = home / "ready"
    if not ready.exists():
        print("Installing Jupyter. This happens only once and takes a minute or two.",
              flush=True)
        venv.create(home, with_pip=True, clear=True)
        subprocess.check_call([python, "-m", "pip", "install", "--quiet",
                               "--disable-pip-version-check", *PACKAGES])
        ready.touch()
    install_kernel(home, python, program)
    print("Starting the notebook. To stop it, press Ctrl+C here.", flush=True)
    args = sys.argv[1:] or ["lab", "SURGE-2.4.ipynb"]
    try:
        sys.exit(subprocess.call([python, "-m", "jupyter", *args], cwd=HERE))
    except KeyboardInterrupt:
        pass


if __name__ == "__main__":
    main()
