/*
 * MOD_V2.0
 * Copyright (c) 2012 OpenDA Association
 * All rights reserved.
 *
 * This file is part of OpenDA.
 *
 * OpenDA is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as
 * published by the Free Software Foundation, either version 3 of
 * the License, or (at your option) any later version.
 *
 * OpenDA is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with OpenDA.  If not, see <http://www.gnu.org/licenses/>.
 */
package org.openda.noiseModels;

import org.openda.core.io.castorgenerated.NoiseGridXML;
import org.openda.core.io.castorgenerated.NoiseItemXML;
import org.openda.core.io.castorgenerated.SpectralNoisePythonModelConfigXML;
import org.openda.exchange.timeseries.TimeUtils;
import org.openda.interfaces.ITime;
import org.openda.utils.geometry.GeometryUtils;
import org.openda.utils.io.CastorUtils;

import java.io.BufferedWriter;
import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.text.ParseException;
import java.util.TimeZone;

/**
 * Reads configuration for a spectral-noise Python model instance.
 */
public class SpectralNoisePythonModelInstanceConfigReader {

	private static final String[] SMOOTHNESS_VALUES = {"rough", "moderate", "smooth", "extraSmooth"};
	private static final String[] TIME_SCALE_UNITS = {"days", "hours", "minutes", "seconds"};
	private static final String[] HORIZONTAL_SCALE_UNITS = {"cm", "m", "km"};
	private final String pythonScript;
	private final String pythonExecutable;
	private double initialValue;
	private String id;

	private String startTime;
	private String stopTime;
	private long dt;
	private double startLongitude;
	private double dx;
	private double stopLongitude;
	private double startLatitude;
	private double dy;
	private double stopLatitude;
	private String timeSmoothness;
	private String spaceSmoothness;
	private double timeCorrelationScale;
	private String timeCorrelationScaleUnit;
	private double spaceCorrelationScale;
	private String spaceCorrelationScaleUnit;
	private double standardDeviation;
	private double[] xArray;
	private double[] yArray;
	private ITime timeHorizon;

	public String getId() {
		return id;
	}

	public double getInitialValue() {
		return initialValue;
	}

	public String getStartTime() {
		return startTime;
	}

	public String getStopTime() {
		return stopTime;
	}

	public long getDt() {
		return dt;
	}

	public double getStartLongitude() {
		return startLongitude;
	}

	public double getDx() {
		return dx;
	}

	public double getStopLongitude() {
		return stopLongitude;
	}

	public double getStartLatitude() {
		return startLatitude;
	}

	public double getDy() {
		return dy;
	}

	public double getStopLatitude() {
		return stopLatitude;
	}

	public String getTimeSmoothness() {
		return timeSmoothness;
	}

	public String getSpaceSmoothness() {
		return spaceSmoothness;
	}

	public double getTimeCorrelationScale() {
		return timeCorrelationScale;
	}

	public String getTimeCorrelationScaleUnit() {
		return timeCorrelationScaleUnit;
	}

	public double getSpaceCorrelationScale() {
		return spaceCorrelationScale;
	}

	public String getSpaceCorrelationScaleUnit() {
		return spaceCorrelationScaleUnit;
	}

	public double getStandardDeviation() {
		return standardDeviation;
	}

	public double[] getXArray() {
		return xArray;
	}

	public double[] getYArray() {
		return yArray;
	}

	public SpectralNoisePythonModelInstanceConfigReader(File configFile) {
		if (configFile == null) {
			throw new IllegalArgumentException("Configuration file must not be null");
		}
		SpectralNoisePythonModelConfigXML parsedConfig = (SpectralNoisePythonModelConfigXML) CastorUtils.parse(configFile, SpectralNoisePythonModelConfigXML.class);
		pythonScript = parsedConfig.getPythonScript();
		pythonExecutable = parsedConfig.getPythonExecutable();

		String[] dateTimes = parsedConfig.getSimulationTimespan().getContent().split(",");
		long tFirstMillis;
		long tSecondMillis;
		long tLastMillis;

		// regular sequence
		try {
			tFirstMillis = TimeUtils.dateString2Millis(dateTimes[0], TimeZone.getTimeZone("UTC"));
		} catch (ParseException e) {
			throw new RuntimeException("Problem parsing dateTimeSequence at first element: " + dateTimes[0]);
		}
		try {
			tSecondMillis = TimeUtils.dateString2Millis(dateTimes[1], TimeZone.getTimeZone("UTC"));
		} catch (ParseException e) {
			throw new RuntimeException("Problem parsing dateTimeSequence at second element: " + dateTimes[1]);
		}
		try {
			tLastMillis = TimeUtils.dateString2Millis(dateTimes[3], TimeZone.getTimeZone("UTC"));
		} catch (ParseException e) {
			throw new RuntimeException("Problem parsing dateTimeSequence at last element: " + dateTimes[3]);
		}
		long tStepMillies = tSecondMillis - tFirstMillis;


		NoiseItemXML noiseItem = parsedConfig.getNoiseItem();
		id = noiseItem.getId();
		timeSmoothness = noiseItem.getTimeSmoothness().toString();
		spaceSmoothness = noiseItem.getSpaceSmoothness().toString();
		initialValue = noiseItem.getInitialValue();
		NoiseGridXML grid = noiseItem.getGrid();
		String xValuesString = grid.getX();
		String[] partsX = xValuesString.split(",");
		String yValuesString = grid.getY();
		String[] partsY = yValuesString.split(",");

		try {
			this.xArray = GeometryUtils.parseGridOneDim(xValuesString);
		} catch (Exception e) {
			throw new RuntimeException("Problems parsing x-grid");
		}
		try {
			this.yArray = GeometryUtils.parseGridOneDim(yValuesString);
		} catch (Exception e) {
			throw new RuntimeException("Problems parsing y-grid");
		}

		startLongitude = Double.parseDouble(partsX[0]);
		dx = Double.parseDouble(partsX[1]) - startLongitude;
		stopLongitude = Double.parseDouble(partsX[3]);

		startLatitude = Double.parseDouble(partsY[0]);
		dy = Double.parseDouble(partsY[1]) - startLatitude;
		stopLatitude = Double.parseDouble(partsY[3]);

		timeCorrelationScale = noiseItem.getTimeCorrelationScale();
		timeCorrelationScaleUnit = noiseItem.getTimeCorrelationScaleUnit().toString();

		spaceCorrelationScale = noiseItem.getHorizontalCorrelationScale();
		spaceCorrelationScaleUnit = noiseItem.getHorizontalCorrelationScaleUnit().toString();

		standardDeviation = noiseItem.getStandardDeviation();
		startTime = dateTimes[0];
		stopTime = dateTimes[3];
		dt = tStepMillies / 1000 / 60; // convert to minutes

		//writeNoiseIni(configFile.toPath().resolveSibling("spectral-noise.ini"));
	}

	public void writeNoiseIni(Path output, String initialNoiseFileName, boolean autoNoise) {

		try (BufferedWriter writer = Files.newBufferedWriter(output, StandardCharsets.UTF_8)) {
			//writer.write("[simulation]\n");
			writer.write(String.format("initial_noise_file = %s\n", initialNoiseFileName));
			writer.write("start_time=" + TimeUtils.mjdToString(timeHorizon.getBeginTime().getMJD()) + "\n");
			writer.write("stop_time=" + TimeUtils.mjdToString(timeHorizon.getEndTime().getMJD()) + "\n");
			writer.write("dt=" + dt + "\n\n");

			//writer.write("[noiseItem" + i + "]\n");
			writer.write("autoNoise=" + autoNoise + "\n");
			writer.write("start_longitude=" + startLongitude + "\n");
			writer.write("dx=" + dx + "\n");
			writer.write("stop_longitude=" + stopLongitude + "\n");
			writer.write("start_latitude=" + startLatitude + "\n");
			writer.write("dy=" + dy + "\n");
			writer.write("stop_latitude=" + stopLatitude + "\n");
			writer.write("time_smoothness=" + timeSmoothness + "\n");
			writer.write("space_smoothness=" + spaceSmoothness + "\n");
			writer.write("time_correlation_scale=" + timeCorrelationScale + "\n");
			writer.write("time_correlation_scale_unit=" + timeCorrelationScaleUnit + "\n");
			writer.write("space_correlation_scale=" + spaceCorrelationScale + "\n");
			writer.write("space_correlation_scale_unit=" + spaceCorrelationScaleUnit + "\n");
			writer.write("standard_deviation=" + standardDeviation + "\n\n");
		} catch (IOException e) {
			throw new RuntimeException("Could not write INI file: " + output, e);
		}
	}

	public void setTimeHorizon(ITime timeHorizon) {
		this.timeHorizon = timeHorizon;
	}

	public String getPythonScript() {
		return pythonScript;
	}

	public String getPythonExecutable() {
		return pythonExecutable;
	}
}
