# Final Computer Project
Describes the code used in the final computer project of NE723 in Fa2026.
Author: Joseph F. Specht IV

## Usage
To run all cases and generate all plots, run `main.py` with python.
```bash
python main.py
```

There are two optional command line arguments: `test` and `mode`.
  1. `--test {a,b,c}` selects a specific test case to execute
  2. `--mode {calc,plot}` selects an execution mode

Notes:
- If only a `--test` argument is passed, the code runs the selected case first in `calc` mode then in `plot` mode.
- You can run `python main.py --help` for a description of the command line arguments.
