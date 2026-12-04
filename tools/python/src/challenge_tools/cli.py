"""The `challenge` command: one entry point for the tools, so a submitting repository installs the
package once and every repository, for every challenge, runs the same commands."""
import sys

from . import __version__

COMMANDS = {
    "check-forecast": ("check_forecast", "check a forecast file before you push it"),
    "check-model": ("check_model", "check the model description in challenge-model.yaml"),
    "cleanup": ("cleanup", "delete forecast files the challenge has already processed"),
    "reforecast": ("reforecast", "reforecasts: the reference dates of a set, one reference date's files, local scoring"),
    "read-results": ("results", "download the published forecasts or scores of every model, filtered"),
    "score": ("score", "score a forecast against the challenge's targets, as the challenge does"),
    "settings": ("settings", "print the addresses the tools find from challenge.yaml"),
    "submit": ("submit", "check a forecast and upload it to the challenge's submissions bucket"),
    "weather": ("weather", "daily NOAA GEFS weather at your sites (dynamical.org): list, history, forecast"),
}


def usage():
    width = max(len(name) for name in COMMANDS)
    lines = [f"challenge-tools {__version__}", "",
             "usage: challenge <command> [arguments]   (challenge <command> --help for each)", ""]
    lines += [f"  {name:<{width}}  {text}" for name, (_, text) in COMMANDS.items()]
    return "\n".join(lines)


def main(argv=None):
    argv = sys.argv[1:] if argv is None else argv
    if not argv or argv[0] in ("-h", "--help"):
        print(usage())
        return
    if argv[0] in ("-V", "--version"):
        print(__version__)
        return
    command = argv[0]
    if command not in COMMANDS:
        sys.exit(f"challenge: unknown command '{command}'\n\n{usage()}")
    import importlib
    module = importlib.import_module(f"challenge_tools.{COMMANDS[command][0]}")
    module.main(argv[1:])
