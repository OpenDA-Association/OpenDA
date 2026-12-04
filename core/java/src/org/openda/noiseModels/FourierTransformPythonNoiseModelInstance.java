package org.openda.noiseModels;

import org.openda.interfaces.*;
import org.openda.utils.Instance;

import java.io.File;
import java.io.IOException;

public class FourierTransformPythonNoiseModelInstance extends Instance implements IStochModelInstance {

	@Override
	public IVector getState() {
		return null;
	}

	@Override
	public IVector getState(int iDomain) {
		return null;
	}

	@Override
	public void axpyOnState(double alpha, IVector vector) {

	}

	@Override
	public void axpyOnState(double alpha, IVector vector, int iDomain) {

	}

	@Override
	public IVector getParameters() {
		return null;
	}

	@Override
	public void setParameters(IVector parameters) {

	}

	@Override
	public void axpyOnParameters(double alpha, IVector vector) {

	}

	@Override
	public IStochVector getStateUncertainty() {
		return null;
	}

	@Override
	public IStochVector getParameterUncertainty() {
		return null;
	}

	@Override
	public IStochVector[] getWhiteNoiseUncertainty(ITime time) {
		return new IStochVector[0];
	}

	@Override
	public boolean isWhiteNoiseStationary() {
		return false;
	}

	@Override
	public ITime[] getWhiteNoiseTimes(ITime timeSpan) {
		return new ITime[0];
	}

	@Override
	public IVector[] getWhiteNoise(ITime timeSpan) {
		return new IVector[0];
	}

	@Override
	public void setWhiteNoise(IVector[] whiteNoise) {

	}

	@Override
	public void axpyOnWhiteNoise(double alpha, IVector[] vector) {

	}

	@Override
	public void setAutomaticNoiseGeneration(boolean value) {

	}

	@Override
	public IObservationOperator getObservationOperator() {
		return null;
	}

	@Override
	public void announceObservedValues(IObservationDescriptions observationDescriptions) {

	}

	@Override
	public IVector getStateScaling() {
		return null;
	}

	@Override
	public IVector[] getStateScaling(IObservationDescriptions observationDescriptions) {
		return new IVector[0];
	}

	@Override
	public IExchangeItem getExchangeItem(String exchangeItemID) {
		return null;
	}

	@Override
	public ITime getTimeHorizon() {
		return null;
	}

	@Override
	public ITime getCurrentTime() {
		return null;
	}

	@Override
	public void compute(ITime targetTime) {
		// Pass current state via file to Python script, run the script with passing parameters written in ini file, and retrieve the updated state from the updated noise file.
		//TODO: where to place and execute the python script?
		//TODO: write netcdf
		try {
			Process process = new ProcessBuilder("python", "path/to/script.py")
				.redirectErrorStream(true)
				.start();
			String output = new String(process.getInputStream().readAllBytes());
			int exitCode = process.waitFor();

			System.out.println(output);
			System.out.println("Exit code: " + exitCode);
		} catch (Exception e) {
			throw new RuntimeException(e);
		}
		// TODO read netcdf

	}

	@Override
	public ILocalizationDomains getLocalizationDomains() {
		return null;
	}

	@Override
	public IVector[] getObservedLocalization(IObservationDescriptions observationDescriptions, double distance) {
		return new IVector[0];
	}

	@Override
	public IVector[] getObservedLocalization(IObservationDescriptions observationDescriptions, double distance, int iDomain) {
		return new IVector[0];
	}

	@Override
	public IModelState saveInternalState() {
		return null;
	}

	@Override
	public void restoreInternalState(IModelState savedInternalState) {

	}

	@Override
	public void releaseInternalState(IModelState savedInternalState) {

	}

	@Override
	public IModelState loadPersistentState(File persistentStateFile) {
		return null;
	}

	@Override
	public File getModelRunDir() {
		return null;
	}

	@Override
	public String[] getExchangeItemIDs() {
		return new String[0];
	}

	@Override
	public String[] getExchangeItemIDs(IExchangeItem.Role role) {
		return new String[0];
	}

	@Override
	public IExchangeItem getDataObjectExchangeItem(String exchangeItemID) {
		return null;
	}

	@Override
	public void finish() {

	}

	@Override
	public void initialize(File workingDir, String[] arguments) {
		// read config
	}

	public static void main(String[] args) {
		try {
			File pathtoPythonScript = new File("C:\\openda\\featureBranchAlpha\\public\\core\\java\\src\\org\\openda\\noiseModels\\generate_noise_2d.py");
			Process process = new ProcessBuilder("python", pathtoPythonScript.getAbsolutePath())
				.directory(pathtoPythonScript.getParentFile())
				.redirectErrorStream(true)
				.start();

			String output = new String(process.getInputStream().readAllBytes());
			int exitCode = process.waitFor();

			System.out.println(output);
			System.out.println("Exit code: " + exitCode);
			// TODO install required packages
		} catch (Exception e) {
			throw new RuntimeException(e);
		}
	}
}
