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
import org.openda.core.io.castorgenerated.types.SmoothnessEnumeration;
import org.openda.core.io.castorgenerated.types.TimeCorrelationScaleUnitXML;
import org.openda.exchange.timeseries.TimeUtils;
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

	public SpectralNoisePythonModelInstanceConfigReader(File configFile) {
		if (configFile == null) {
			throw new IllegalArgumentException("Configuration file must not be null");
		}
		SpectralNoisePythonModelConfigXML parsedConfig = (SpectralNoisePythonModelConfigXML) CastorUtils.parse(configFile, SpectralNoisePythonModelConfigXML.class);
		int noiseItemCount = parsedConfig.getNoiseItemCount();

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

		for (int i = 0; i < noiseItemCount; i++) {
			NoiseItemXML noiseItem = parsedConfig.getNoiseItem(i);
			String timeSmoothness = noiseItem.getTimeSmoothness().toString();
			String spaceSmoothness = noiseItem.getSpaceSmoothness().toString();
			NoiseGridXML grid = noiseItem.getGrid();
			String x = grid.getX();
			String[] partsX = x.split(",");
			String y = grid.getY();
			String[] partsY = y.split(",");

			double startX = Double.parseDouble(partsX[0]);
			double stepX = Double.parseDouble(partsX[1]) - startX;
			double stopX = Double.parseDouble(partsX[3]);

			double startY = Double.parseDouble(partsY[0]);
			double stepY = Double.parseDouble(partsY[1]) - startY;
			double stopY = Double.parseDouble(partsY[3]);

			double timeCorrelationScale = noiseItem.getTimeCorrelationScale();
			String timeCorrelationScaleUnit = noiseItem.getTimeCorrelationScaleUnit().toString();

			double horizontalCorrelationScale = noiseItem.getHorizontalCorrelationScale();
			String horizontalScaleUnit = noiseItem.getHorizontalCorrelationScaleUnit().toString();

			double standardDeviation = noiseItem.getStandardDeviation();

			Path output = configFile.toPath().resolveSibling("spectral-noise.ini");

			try (BufferedWriter writer = Files.newBufferedWriter(output, StandardCharsets.UTF_8)) {
				//writer.write("[simulation]\n");
				writer.write("start_time=" + dateTimes[0] + "\n");
				writer.write("stop_time=" + dateTimes[3] + "\n");
				writer.write("dt=" + tStepMillies + "\n\n");// TODO convert to millies

				//writer.write("[noiseItem" + i + "]\n");
				writer.write("start_longitude=" + startX + "\n");
				writer.write("dx=" + stepX + "\n");
				writer.write("stop_longitude=" + stopX + "\n");
				writer.write("start_latitude=" + startY + "\n");
				writer.write("dy=" + stepY + "\n");
				writer.write("stop_latitude=" + stopY + "\n");
				writer.write("time_smoothness=" + timeSmoothness + "\n");
				writer.write("space_smoothness=" + spaceSmoothness + "\n");
				writer.write("time_correlation_scale=" + timeCorrelationScale + "\n");
				writer.write("time_correlation_scale_unit=" + timeCorrelationScaleUnit + "\n");
				writer.write("space_correlation_scale=" + horizontalCorrelationScale + "\n");
				writer.write("space_correlation_scale_unit=" + horizontalScaleUnit + "\n");
				writer.write("standard_deviation=" + standardDeviation + "\n\n");
			} catch (IOException e) {
				throw new RuntimeException("Could not write INI file: " + output, e);
			}
		}
	}
}
