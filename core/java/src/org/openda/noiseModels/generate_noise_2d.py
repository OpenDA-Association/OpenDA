"""Generate 2D noise from a configuration file.

Pass the configuration path as an optional argument; it defaults to
noise2d_config.ini in the current directory. Relative configuration paths are
resolved against the current directory; relative input and output filenames
are resolved against the configuration file's directory.
The configuration may be sectionless or use a [noise] section. Values may be
quoted.
All model settings are required except initial_noise_file, which defaults to
None, initial_value, which defaults to the model's configured value, and
output_noise_file, which defaults to noise2d.nc. Set seed_number to an integer
for reproducible output or None for fresh randomness on each run. Set
initial_value to a number for a uniform initial field or "random" for a
spatially correlated random initial field. Existing output files are
overwritten with a warning. Set generate_figure to True to display a figure;
it defaults to False.
When run as a script, prints the Python executable, script, and configuration
paths at startup.
"""

import argparse
import configparser
from pathlib import Path
import sys

import matern_openda_2d_spectral as model


_SETTING_TYPES = {
    "dt": float,
    "start_time": str,
    "stop_time": str,
    "standard_deviation": float,
    "seed_number": int,
    "initial_value": str,
    "autoNoise": bool,
    "time_correlation_scale": float,
    "time_correlation_scale_unit": str,
    "space_correlation_scale": float,
    "space_correlation_scale_unit": str,
    "dx": float,
    "dy": float,
    "start_longitude": float,
    "stop_longitude": float,
    "start_latitude": float,
    "stop_latitude": float,
    "time_smoothness": str,
    "space_smoothness": str,
    "initial_noise_file": str,
    "output_noise_file": str,
    "generate_figure": bool,
}


def load_configuration(filename="noise2d_config.ini"):
    """Read model settings, raising an error for missing or invalid values."""
    text = Path(filename).read_text(encoding="utf-8-sig")
    first_line = next(
        (line.strip() for line in text.splitlines()
         if line.strip() and not line.lstrip().startswith(("#", ";"))),
        "",
    )
    if not first_line.startswith("["):
        text = "[noise]\n" + text
    parser = configparser.ConfigParser(
        interpolation=None, inline_comment_prefixes=("#", ";")
    )
    parser.read_string(text, source=str(filename))
    if parser.sections() != ["noise"]:
        raise ValueError("Configuration must contain only a [noise] section")
    section = parser["noise"]
    setting_names = {name.lower() for name in _SETTING_TYPES}
    unknown = set(section) - setting_names
    if unknown:
        raise ValueError(f"Unknown configuration settings: {', '.join(sorted(unknown))}")

    settings = {}
    for name, value_type in _SETTING_TYPES.items():
        option_name = name.lower()
        if option_name not in section:
            if name == "initial_noise_file":
                settings[name] = None
                continue
            if name == "seed_number":
                settings[name] = model.seed_number
                continue
            if name == "initial_value":
                settings[name] = model.initial_value
                continue
            if name == "output_noise_file":
                settings[name] = "noise2d.nc"
                continue
            if name == "generate_figure":
                settings[name] = False
                continue
            raise ValueError(f"Missing required configuration setting: {name}")
        value = section[option_name].strip()
        if value and value[0] in ("'", '"'):
            if len(value) < 2 or value[-1] != value[0]:
                raise ValueError(f"Unmatched quote in configuration setting: {name}")
            value = value[1:-1]
        if name == "initial_noise_file" and value.lower() in ("", "none"):
            settings[name] = None
            continue
        if name == "seed_number" and value.lower() == "none":
            settings[name] = None
            continue
        if name == "initial_value":
            if value.lower() == "random":
                settings[name] = "random"
                continue
            try:
                settings[name] = float(value)
            except ValueError as exc:
                raise ValueError(
                    "initial_value must be a number or 'random'"
                ) from exc
            continue
        if not value:
            raise ValueError(f"Configuration setting cannot be empty: {name}")
        if value_type is bool:
            if value.lower() not in configparser.ConfigParser.BOOLEAN_STATES:
                raise ValueError(f"Invalid boolean for configuration setting: {name}")
            settings[name] = configparser.ConfigParser.BOOLEAN_STATES[value.lower()]
        else:
            try:
                settings[name] = value_type(value)
            except ValueError as exc:
                raise ValueError(f"Invalid value for configuration setting: {name}") from exc
    return settings


def run(filename="noise2d_config.ini", seed=None, initial_seed=None):
    settings = load_configuration(filename)
    generate_figure = settings.pop("generate_figure")
    config_directory = Path(filename).resolve().parent
    for name in ("initial_noise_file", "output_noise_file"):
        if settings[name] is not None:
            settings[name] = str(config_directory / settings[name])
    original_settings = {name: getattr(model, name) for name in settings}
    try:
        for name, value in settings.items():
            setattr(model, name, value)
        result = model.generate_noise(seed_override=seed, initial_seed_override=initial_seed)
        times, _, longitudes, latitudes, fields = result
        model.write_noise(
            settings["output_noise_file"], times, longitudes, latitudes, fields,
            overwrite=True,
        )
        if generate_figure:
            model.plot_noise(*result)
        return result
    finally:
        for name, value in original_settings.items():
            setattr(model, name, value)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "config",
        nargs="?",
        default="noise2d_config.ini",
        help="configuration file path (default: noise2d_config.ini)",
    )
    parser.add_argument(
        "--seed",
        type=int,
        default=None,
        help="random seed for reproducible noise generation (default: use seed from configuration)",
    )
    parser.add_argument(
        "--initial-seed",
        type=int,
        default=None,
        help="seed for initial_value='random' (defaults to --seed)",
    )
    args = parser.parse_args()
    print(f"Python executable: {sys.executable}", flush=True)
    print(f"Script: {Path(__file__).resolve()}", flush=True)
    print(f"Configuration: {Path(args.config).resolve()}", flush=True)
    run(args.config, seed=args.seed, initial_seed=args.initial_seed)
