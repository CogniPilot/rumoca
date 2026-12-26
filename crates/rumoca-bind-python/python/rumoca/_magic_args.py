"""Shared command grammar for Modelica cells in native Python and Pyodide."""

import argparse
import shlex


class ModelicaMagicError(Exception):
    """A user-facing error from the ``%%modelica`` magic.

    Raised by the IPython-independent core so the IPython wrapper can render it
    as a clean ``UsageError`` without this module importing IPython at all.
    """


def _build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(add_help=False, allow_abbrev=False)
    parser.add_argument("subcommand", nargs="?", default="compile")
    parser.add_argument("export_target", nargs="?", default=None)
    parser.add_argument("--model", "-m", default=None)
    parser.add_argument("--roots", default=None)
    parser.add_argument("--name", "-n", default=None)
    parser.add_argument("--quiet", "-q", action="store_true")
    parser.add_argument("--t-end", dest="t_end", type=float, default=None)
    parser.add_argument("--dt", type=float, default=None)
    parser.add_argument("--solver", default="auto")
    parser.add_argument("--rtol", type=float, default=None)
    parser.add_argument("--atol", type=float, default=None)
    return parser


def parse_line(line: str) -> argparse.Namespace:
    parser = _build_parser()
    try:
        args, extra = parser.parse_known_args(shlex.split(line))
    except SystemExit as error:  # argparse calls sys.exit on bad input
        raise ModelicaMagicError(f"could not parse magic line: {line!r}") from error
    if extra:
        raise ModelicaMagicError(f"unknown argument(s): {' '.join(extra)}")
    # `export` takes the target as its single positional; for `compile`/`sim`
    # there is no second positional.
    if args.subcommand != "export" and args.export_target is not None:
        raise ModelicaMagicError(
            f"unexpected argument {args.export_target!r} for '{args.subcommand}'"
        )
    return args
