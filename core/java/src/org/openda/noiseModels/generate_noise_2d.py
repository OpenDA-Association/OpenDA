"""Generate 2D noise from noise2d_config.ini in the current directory.

The configuration may be sectionless or use a [noise] section. Values may be
quoted and relative filenames are resolved against the current directory.
All model settings are required except initial_noise_file, which defaults to
None, and output_noise_file, which defaults to noise2d.nc. Existing output
files are overwritten with a warning. Set generate_figure to True to display a
figure; it defaults to False.
"""

import configparser
from pathlib import Path

import matern_openda_2d_spectral as model


_SETTING_TYPES = {
    "dt": float,
    "start_time": str,
    "stop_time": str,
    "standard_deviation": float,
    "forecast": bool,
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
    unknown = set(section) - _SETTING_TYPES.keys()
    if unknown:
        raise ValueError(f"Unknown configuration settings: {', '.join(sorted(unknown))}")

    settings = {}
    for name, value_type in _SETTING_TYPES.items():
        if name not in section:
            if name == "initial_noise_file":
                settings[name] = None
                continue
            if name == "output_noise_file":
                settings[name] = "noise2d.nc"
                continue
            if name == "generate_figure":
                settings[name] = False
                continue
            raise ValueError(f"Missing required configuration setting: {name}")
        value = section[name].strip()
        if value and value[0] in ("'", '"'):
            if len(value) < 2 or value[-1] != value[0]:
                raise ValueError(f"Unmatched quote in configuration setting: {name}")
            value = value[1:-1]
        if name == "initial_noise_file" and value.lower() in ("", "none"):
            settings[name] = None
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


def run(filename="noise2d_config.ini"):
    settings = load_configuration(filename)
    generate_figure = settings.pop("generate_figure")
    original_settings = {name: getattr(model, name) for name in settings}
    try:
        for name, value in settings.items():
            setattr(model, name, value)
        result = model.generate_noise()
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
    run()
