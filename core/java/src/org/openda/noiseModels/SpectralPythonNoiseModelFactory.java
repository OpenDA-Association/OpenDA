/* MOD_V2.0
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

import org.openda.blackbox.interfaces.ITimeHorizonConsumer;
import org.openda.interfaces.IStochModelFactory;
import org.openda.interfaces.IStochModelInstance;
import org.openda.interfaces.IStochModelPostProcessor;
import org.openda.interfaces.ITime;

import java.io.File;

/**
 * Factory for spatially and temporally correlated noise in 2d, generated with a
 * Python based spectral (Fourier transform) noise model. The configuration is
 * described by spectralNoisePythonModelInstance.xsd.
 */
public class SpectralPythonNoiseModelFactory implements IStochModelFactory, ITimeHorizonConsumer {
	protected File workingDir = null;
	protected String[] arguments = null;
	protected ITime timeHorizon = null;

	public void setTimeHorizon(ITime timeHorizon) {
		this.timeHorizon = timeHorizon;
	}

	public void initialize(File workingDir, String[] arguments) {
		this.workingDir = workingDir;
		this.arguments = arguments;
	}

	public IStochModelInstance getInstance(OutputLevel outputLevel) {
		FourierTransformPythonNoiseModelInstance result = new FourierTransformPythonNoiseModelInstance(this.timeHorizon);
		result.initialize(this.workingDir, this.arguments);
		return result;
	}

	public IStochModelPostProcessor getPostprocessorInstance(File instanceDir) {
		throw new UnsupportedOperationException("org.openda.noiseModels.SpectralPythonNoiseModelFactory.getPostprocessorInstance(): Not implemented yet.");
	}

	public void finish() {
		// no action needed (yet)
	}

	public String toString() {
		String result = "SpectralPythonNoiseModelFactory(" + this.getClass().getName() + "){";
		if (this.workingDir != null) {
			result += "\n   " + workingDir.getAbsolutePath();
			if (this.arguments != null && this.arguments.length > 0) {
				result += "," + arguments[0];
			}
		}
		result += "}";
		return result;
	}
}
