"""Generate Matérn space-time noise with separable 2D spectral sampling.

Set either NetCDF filename to enable input or output. The input file must
contain a noise(time, latitude, longitude) variable and matching coordinates;
start_time must match exactly one time in the file. No interpolation is done.
Output is NetCDF4 with CF-style time and coordinate variables. Existing output
files are not overwritten.
"""

from datetime import datetime, timedelta
from math import gamma
from pathlib import Path
import warnings

import numpy as np


# Grid and noise settings
dt = 20  # minutes
# start_time = "200612010000"
# stop_time = "200612030000"
start_time = "200612020000"
stop_time = "200612040000"
standard_deviation = 0.03
initial_value = 0.1  # Scalar or "random"
autoNoise = False
seed_number = None

# Optional NetCDF filenames; None disables the corresponding operation.
# Input replaces initial_value with the field at start_time.
# initial_noise_file = None
# output_noise_file = None
initial_noise_file = "realization2d_200612010000_200612030000.nc"
output_noise_file = "realization2d_" + start_time + "_" + stop_time + ".nc"

# Correlation scales
time_correlation_scale = 6
time_correlation_scale_unit = "hours"
space_correlation_scale = 165
space_correlation_scale_unit = "km"

# Grid bounds and steps
dx = 1  # longitude degrees
dy = 1  # latitude degrees
start_longitude = -12
stop_longitude = 14
start_latitude = 48
stop_latitude = 63

# Smoothness choices: "rough", "moderate", "smooth", or "very_smooth" (Gaussian).
time_smoothness = "rough"
space_smoothness = "very_smooth"

_SMOOTHNESS_VALUES = {"rough": 0, "moderate": 1, "smooth": 2, "very_smooth": -1}
_USE_SETTINGS = object()


def _matern_spectral_density_1d(omega, p, rho):
    """Return the unit-variance 1D Matérn spectral density."""
    if p == -1:
        return rho / np.sqrt(2 * np.pi) * np.exp(-0.5 * rho**2 * omega**2)

    nu = p + 0.5
    coefficient = gamma(nu + 0.5) * (2 * nu) ** nu / (
        gamma(nu) * np.sqrt(np.pi) * rho ** (2 * nu)
    )
    return coefficient / (2 * nu / rho**2 + omega**2) ** (nu + 0.5)


def _matern_spectral_density_2d(k_squared, p, rho):
    """Return the unit-variance isotropic 2D Matérn spectral density."""
    if p == -1:
        return rho**2 / (2 * np.pi) * np.exp(-0.5 * rho**2 * k_squared)

    nu = p + 0.5
    alpha_squared = 2 * nu / rho**2
    return nu * alpha_squared**nu / (
        np.pi * (alpha_squared + k_squared) ** (nu + 1)
    )


def _parse_correlation_scale(value, unit, units, description):
    unit_key = unit.strip().lower()
    if unit_key not in units:
        raise ValueError(f"Unsupported {description} correlation scale unit: {unit}")
    scale = float(value) * units[unit_key]
    if not np.isfinite(scale) or scale <= 0:
        raise ValueError(f"{description} correlation scale must be finite and positive")
    return scale


def read_initial_noise(filename, start, longitudes, latitudes):
    """Read the initial field at start on the configured spatial grid."""
    from netCDF4 import Dataset, num2date

    with Dataset(filename, "r") as dataset:
        required = ("time", "latitude", "longitude", "noise")
        missing = [name for name in required if name not in dataset.variables]
        if missing:
            raise ValueError(f"NetCDF input is missing variables: {', '.join(missing)}")
        time_var = dataset.variables["time"]
        lat_var = dataset.variables["latitude"]
        lon_var = dataset.variables["longitude"]
        noise_var = dataset.variables["noise"]
        if (
            time_var.dimensions != ("time",)
            or lat_var.dimensions != ("latitude",)
            or lon_var.dimensions != ("longitude",)
            or noise_var.dimensions != ("time", "latitude", "longitude")
        ):
            raise ValueError("NetCDF input variables have incompatible dimensions")
        for variable, expected, name in (
            (lat_var, latitudes, "latitude"),
            (lon_var, longitudes, "longitude"),
        ):
            actual = variable[:]
            if (
                np.ma.is_masked(actual)
                or actual.shape != expected.shape
                or not np.all(np.isfinite(actual))
                or not np.allclose(actual, expected, rtol=0, atol=1e-8)
            ):
                raise ValueError(f"NetCDF input {name} coordinates do not match the grid")

        if "units" not in time_var.ncattrs():
            raise ValueError("NetCDF input time variable must have units")
        calendar = getattr(time_var, "calendar", "standard")
        if calendar not in ("standard", "gregorian", "proleptic_gregorian"):
            raise ValueError(f"Unsupported NetCDF time calendar: {calendar}")
        values = time_var[:]
        if np.ma.is_masked(values) or not np.all(np.isfinite(values)):
            raise ValueError("NetCDF input time values must be finite and unmasked")
        dates = num2date(
            values, time_var.units, calendar=calendar, only_use_cftime_datetimes=False
        )
        matches = [index for index, value in enumerate(dates) if value == start]
        if len(matches) != 1:
            raise ValueError(
                f"NetCDF input must contain start_time {start:%Y%m%d%H%M} exactly once; "
                f"found {len(matches)} matches"
            )
        initial = noise_var[matches[0], :, :]
        if np.ma.is_masked(initial) or not np.all(np.isfinite(initial)):
            raise ValueError("NetCDF initial noise must be finite and unmasked")
        return np.asarray(initial, dtype=float)


def write_noise(filename, times, longitudes, latitudes, fields, *, overwrite=False):
    """Write fields to NetCDF4, optionally replacing an existing file."""
    from netCDF4 import Dataset, date2num

    if overwrite and Path(filename).exists():
        warnings.warn(f"Overwriting existing noise file: {filename}", UserWarning)
    mode = "w" if overwrite else "x"
    with Dataset(filename, mode, format="NETCDF4") as dataset:
        dataset.createDimension("time", len(times))
        dataset.createDimension("latitude", len(latitudes))
        dataset.createDimension("longitude", len(longitudes))
        time_var = dataset.createVariable("time", "f8", ("time",))
        time_var.units = "seconds since 1970-01-01 00:00:00"
        time_var.calendar = "standard"
        time_var.standard_name = "time"
        time_var[:] = date2num(times, time_var.units, calendar=time_var.calendar)
        lat_var = dataset.createVariable("latitude", "f8", ("latitude",))
        lat_var.units = "degrees_north"
        lat_var.standard_name = "latitude"
        lat_var[:] = latitudes
        lon_var = dataset.createVariable("longitude", "f8", ("longitude",))
        lon_var.units = "degrees_east"
        lon_var.standard_name = "longitude"
        lon_var[:] = longitudes
        noise_var = dataset.createVariable(
            "noise", "f8", ("time", "latitude", "longitude")
        )
        noise_var.long_name = "noise realization"
        noise_var[:] = fields


def generate_noise(
    *,
    run_start=None,
    run_stop=None,
    initial_noise_file_override=_USE_SETTINGS,
    initial_value_override=None,
    initial_seed_override=None,
    seed_override=None,
    autoNoise_override=None,
):
    """Generate a field using the module settings, with optional per-run overrides."""
    run_initial_value = initial_value if initial_value_override is None else initial_value_override
    run_initial_file = (
        initial_noise_file
        if initial_noise_file_override is _USE_SETTINGS
        else initial_noise_file_override
    )
    run_initial_seed = initial_seed_override
    run_seed = seed_number if seed_override is None else seed_override
    run_autoNoise = autoNoise if autoNoise_override is None else autoNoise_override
    time_units = {
        "second": 1 / 60,
        "seconds": 1 / 60,
        "minute": 1,
        "minutes": 1,
        "hour": 60,
        "hours": 60,
        "day": 1440,
        "days": 1440,
        "week": 10080,
        "weeks": 10080,
    }
    space_units = {
        "km": 1,
        "kilometer": 1,
        "kilometers": 1,
        "kilometre": 1,
        "kilometres": 1,
        "m": 0.001,
        "meter": 0.001,
        "meters": 0.001,
        "metre": 0.001,
        "metres": 0.001,
    }

    step_t, step_x, step_y = float(dt), float(dx), float(dy)
    initial_is_random = (
        isinstance(run_initial_value, str)
        and run_initial_value.lower() == "random"
    )
    values = (
        start_longitude,
        stop_longitude,
        start_latitude,
        stop_latitude,
        standard_deviation,
    )
    if not all(np.isfinite(float(value)) for value in values):
        raise ValueError("Grid bounds and noise values must be finite")
    if not initial_is_random and not np.isfinite(float(run_initial_value)):
        raise ValueError("initial_value must be finite or 'random'")
    if not all(np.isfinite(step) and step > 0 for step in (step_t, step_x, step_y)):
        raise ValueError("Grid steps must be finite and positive")
    if standard_deviation < 0:
        raise ValueError("standard_deviation must be nonnegative")
    if not -180 <= start_longitude <= stop_longitude <= 180:
        raise ValueError("Invalid longitude bounds")
    if not -90 < start_latitude <= stop_latitude < 90:
        raise ValueError("Invalid latitude bounds")
    for name, value in (
        ("time_smoothness", time_smoothness),
        ("space_smoothness", space_smoothness),
    ):
        if not isinstance(value, str) or value not in _SMOOTHNESS_VALUES:
            raise ValueError(
                f"{name} must be 'rough', 'moderate', 'smooth', or 'very_smooth'"
            )
    time_p = _SMOOTHNESS_VALUES[time_smoothness]
    space_p = _SMOOTHNESS_VALUES[space_smoothness]

    rho_t = _parse_correlation_scale(
        time_correlation_scale, time_correlation_scale_unit, time_units, "time"
    )
    rho_space = _parse_correlation_scale(
        space_correlation_scale, space_correlation_scale_unit, space_units, "space"
    )
    start = datetime.strptime(start_time, "%Y%m%d%H%M") if run_start is None else run_start
    stop = datetime.strptime(stop_time, "%Y%m%d%H%M") if run_stop is None else run_stop
    if not isinstance(start, datetime) or not isinstance(stop, datetime):
        raise ValueError("run_start and run_stop must be datetime values")
    if start.utcoffset() is not None or stop.utcoffset() is not None:
        raise ValueError("run_start and run_stop must be timezone-naive")
    if stop < start:
        raise ValueError("stop_time must not precede start_time")
    if not isinstance(run_autoNoise, bool):
        raise ValueError("autoNoise must be True or False")

    elapsed_minutes = (
        np.arange(int(np.floor((stop - start).total_seconds() / 60 / step_t)) + 1)
        * step_t
    )
    times = [start + timedelta(minutes=float(value)) for value in elapsed_minutes]
    longitudes = start_longitude + np.arange(
        int(np.floor((stop_longitude - start_longitude) / step_x)) + 1
    ) * step_x
    latitudes = start_latitude + np.arange(
        int(np.floor((stop_latitude - start_latitude) / step_y)) + 1
    ) * step_y
    nt, ny, nx = len(times), len(latitudes), len(longitudes)
    
    # Calculate grid spacing in km (needed for initial seed generation)
    km_per_degree = np.pi * 6371.0088 / 180
    dx_km = step_x * km_per_degree * np.cos(
        np.deg2rad((start_latitude + stop_latitude) / 2)
    )
    dy_km = step_y * km_per_degree
    
    if run_initial_file is None and initial_is_random:
        # Generate random initial field with correct spatial covariance
        if run_initial_seed is not None:
            initial_seed = int(run_initial_seed)
        else:
            initial_seed = run_seed
        rng_init = np.random.default_rng(initial_seed)
        
        # Use same spatial FFT approach as main noise generation
        spatial_refinement = 2
        fft_dx = dx_km / spatial_refinement
        fft_dy = dy_km / spatial_refinement
        size_x_minimum = max(
            2 * spatial_refinement * nx,
            int(np.ceil(20 * rho_space / fft_dx)),
        )
        size_y_minimum = max(
            2 * spatial_refinement * ny,
            int(np.ceil(20 * rho_space / fft_dy)),
        )
        size_x = 1 << (size_x_minimum - 1).bit_length()
        size_y = 1 << (size_y_minimum - 1).bit_length()

        kx = 2 * np.pi * np.fft.rfftfreq(size_x, d=fft_dx)
        ky = 2 * np.pi * np.fft.fftfreq(size_y, d=fft_dy)
        k_squared = ky[:, None] ** 2 + kx[None, :] ** 2
        spatial_density = _matern_spectral_density_2d(
            k_squared, space_p, rho_space
        )
        spatial_power = (2 * np.pi) ** 2 * spatial_density / (fft_dx * fft_dy)
        spatial_variance = np.fft.irfft2(spatial_power, s=(size_y, size_x))[0, 0]
        spatial_power /= spatial_variance

        # Generate random white noise and filter with spatial correlation
        white = rng_init.standard_normal((size_y, size_x))
        spatial_spectrum = np.fft.rfft2(white)
        initial_field = np.fft.irfft2(
            spatial_spectrum * np.sqrt(spatial_power),
            s=(size_y, size_x),
        )
        initial = standard_deviation * initial_field[
            : spatial_refinement * ny : spatial_refinement,
            : spatial_refinement * nx : spatial_refinement,
        ]
    elif run_initial_file is None:
        if run_initial_seed is not None:
            raise ValueError(
                "initial_seed_override requires initial_value='random' "
                "when initial_noise_file is not specified"
            )
        initial = run_initial_value
    else:
        initial = read_initial_noise(run_initial_file, start, longitudes, latitudes)

    rng = np.random.default_rng(run_seed)

    # Introduce temporal_refinement to include more of the Matérn spectrum's high-frequency components (Nyquist frequency).
    # The larger temporal_refinement, the more high-frequency temporal components are captured, but it increases computational cost.
    # It is not tested as an optimal value, but we start with 4.
    # Factors 2 and 20 are introduced in determining the temporal_size_minimum, to do padding to reduce wrap-around effects in the output of FFT.
    temporal_refinement = 4
    fft_dt = step_t / temporal_refinement
    temporal_size_minimum = max(
        2 * temporal_refinement * nt,
        int(np.ceil(20 * rho_t / fft_dt)),
    )
    # Round temporal_size_minimum up to the next power of 2 for efficient FFT computation.
    temporal_size = 1 << (temporal_size_minimum - 1).bit_length()
    omega_t = 2 * np.pi * np.fft.rfftfreq(temporal_size, d=fft_dt)
    # Compute the temporal power spectrum using the Matérn spectral density.
    temporal_power = (
        2 * np.pi
        * _matern_spectral_density_1d(omega_t, time_p, rho_t)
        / fft_dt
    )
    # Compute the temporal covariance and correlation functions using the inverse FFT of the temporal power spectrum.
    temporal_covariance = np.fft.irfft(temporal_power, n=temporal_size)
    temporal_correlation = (
        temporal_covariance[: temporal_refinement * nt : temporal_refinement]
        / temporal_covariance[0]
    )
    # Normalize the temporal power spectrum by the zero-lag covariance to ensure unit variance.
    temporal_power /= temporal_covariance[0]

    if not run_autoNoise:
        fields = np.broadcast_to(
            initial * temporal_correlation[:, None, None], (nt, ny, nx)
        ).copy()
    elif standard_deviation == 0:
        if np.any(np.asarray(initial) != 0):
            raise ValueError("Initial noise must be zero when standard_deviation is zero")
        fields = np.zeros((nt, ny, nx))
    else:
        spatial_refinement = 2
        fft_dx = dx_km / spatial_refinement
        fft_dy = dy_km / spatial_refinement
        size_x_minimum = max(
            2 * spatial_refinement * nx,
            int(np.ceil(20 * rho_space / fft_dx)),
        )
        size_y_minimum = max(
            2 * spatial_refinement * ny,
            int(np.ceil(20 * rho_space / fft_dy)),
        )
        size_x = 1 << (size_x_minimum - 1).bit_length()
        size_y = 1 << (size_y_minimum - 1).bit_length()

        kx = 2 * np.pi * np.fft.rfftfreq(size_x, d=fft_dx)
        ky = 2 * np.pi * np.fft.fftfreq(size_y, d=fft_dy)
        k_squared = ky[:, None] ** 2 + kx[None, :] ** 2
        spatial_density = _matern_spectral_density_2d(
            k_squared, space_p, rho_space
        )
        spatial_power = (2 * np.pi) ** 2 * spatial_density / (fft_dx * fft_dy)
        spatial_variance = np.fft.irfft2(spatial_power, s=(size_y, size_x))[0, 0]
        spatial_power /= spatial_variance

        temporal_fields = np.empty((nt, size_y * size_x))
        for first in range(0, size_y * size_x, 64):
            last = min(first + 64, size_y * size_x)
            white = rng.standard_normal((temporal_size, last - first))
            filtered = np.fft.irfft(
                np.fft.rfft(white, axis=0) * np.sqrt(temporal_power[:, None]),
                n=temporal_size,
                axis=0,
            )
            temporal_fields[:, first:last] = filtered[
                : temporal_refinement * nt : temporal_refinement
            ]

        temporal_fields = temporal_fields.reshape(nt, size_y, size_x)
        spatial_spectrum = np.fft.rfft2(temporal_fields, axes=(-2, -1))
        fields = np.fft.irfft2(
            spatial_spectrum * np.sqrt(spatial_power),
            s=(size_y, size_x),
            axes=(-2, -1),
        )
        fields = standard_deviation * fields[
            :,
            : spatial_refinement * ny : spatial_refinement,
            : spatial_refinement * nx : spatial_refinement,
        ]
        fields += temporal_correlation[:, None, None] * (
            initial - fields[0]
        )
        fields[0] = initial

    return times, elapsed_minutes, longitudes, latitudes, fields


def plot_noise(times, elapsed_minutes, longitudes, latitudes, fields):
    import matplotlib.pyplot as plt

    color_limit = max(float(np.max(np.abs(fields))), np.finfo(float).eps)
    six_hourly_minutes = np.arange(
        0,
        elapsed_minutes[-1] + 1e-9,
        360.0,
    )
    indices = []
    for target_minutes in six_hourly_minutes:
        index = int(np.argmin(np.abs(elapsed_minutes - target_minutes)))
        if not np.isclose(elapsed_minutes[index], target_minutes, rtol=0, atol=1e-9):
            warnings.warn(
                f"Six-hourly map at {target_minutes:g} minutes uses nearest sample "
                f"at {elapsed_minutes[index]:g} minutes",
                RuntimeWarning,
            )
        if index not in indices:
            indices.append(index)

    columns = min(3, len(indices))
    rows = (len(indices) + columns - 1) // columns
    fig, axes = plt.subplots(
        rows,
        columns,
        figsize=(5 * columns, 4 * rows),
        constrained_layout=True,
        squeeze=False,
    )
    for ax, index in zip(axes.flat, indices):
        image = ax.pcolormesh(
            longitudes,
            latitudes,
            fields[index],
            shading="nearest",
            cmap="RdBu_r",
            vmin=-color_limit,
            vmax=color_limit,
        )
        ax.set(
            xlabel="Longitude (degrees)",
            ylabel="Latitude (degrees)",
            title=times[index].strftime("%Y-%m-%d %H:%M"),
        )
        ax.set_aspect(
            1 / np.cos(np.deg2rad((start_latitude + stop_latitude) / 2))
        )
    for ax in axes.flat[len(indices) :]:
        ax.set_visible(False)
    fig.colorbar(image, ax=list(axes.flat[: len(indices)]), label="Noise")
    mode = "autoNoise" if autoNoise else "initial-only"
    fig.suptitle(
        f"Matérn space-time {mode}: time smoothness={time_smoothness}, "
        f"space smoothness={space_smoothness} (spectral method)"
    )
    plt.show()


if __name__ == "__main__":
    result = generate_noise()
    if output_noise_file is not None:
        times, _, longitudes, latitudes, fields = result
        write_noise(output_noise_file, times, longitudes, latitudes, fields)
    plot_noise(*result)
