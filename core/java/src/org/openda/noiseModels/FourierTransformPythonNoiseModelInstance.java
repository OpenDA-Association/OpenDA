package org.openda.noiseModels;

import org.openda.exchange.dataobjects.NetcdfDataObject;
import org.openda.interfaces.*;
import org.openda.utils.Instance;
import org.openda.utils.Time;
import org.openda.utils.TreeVector;
import org.openda.utils.Vector;

import java.io.File;

public class FourierTransformPythonNoiseModelInstance extends Instance implements IStochModelInstance {

	protected TreeVector state = null;
	protected double t;
	protected static int nextInstanceNumber = 1;
	protected int thisInstanceNumber = 0;

	// Configuration
	protected File workingDir = null;
	protected String configString = null;

	public IVector getState(int iDomain) {
		return this.getState();
	}

	public IVector getState() {
		return this.state.clone();
	}

	public void axpyOnState(double alpha, IVector vector) {
		this.state.axpy(alpha, vector); // nothing special for this model
	}

	public void axpyOnState(double alpha, IVector vector, int iDomain) {
		throw new UnsupportedOperationException("org.costa.noiseModels.MapNoisModel.axpyOnState(double alpha, IVector vector, int iDomain): Not implemented yet.");
	}

	@Override
	public IVector getParameters() {
		// What does this do?
		return null;
	}

	@Override
	public void setParameters(IVector parameters) {
		// What does this do?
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

	public ITime getTimeHorizon() {
		// TODO: get from config file reader
		/*Time timeHorizon = new Time(this.pars.get("t_start"), this.pars.get("t_stop"));
		timeHorizon.setStep(this.pars.get("t_step"));
		return timeHorizon;*/
		return null;
	}

	@Override
	public ITime getCurrentTime() {
		return new Time(this.t);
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
		NetcdfDataObject noiseDataObject = new NetcdfDataObject();
		noiseDataObject.initialize(new File(workingDir, "noise2D"), new String[]{"noise2d_out.nc", "true", "false"});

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
		// put values into state vector
	}

	@Override
	public void releaseInternalState(IModelState savedInternalState) {
		// clear state vector
	}

	@Override
	public IModelState loadPersistentState(File persistentStateFile) {
		// Read state from file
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
		this.thisInstanceNumber = nextInstanceNumber;
		nextInstanceNumber++;

		// configuration
		this.workingDir = workingDir;
		this.configString = arguments[0];
		SpectralNoisePythonModelInstanceConfigReader config = new SpectralNoisePythonModelInstanceConfigReader(new File(this.workingDir, this.configString));
		System.out.println("FourierTransformPythonNoiseModelInstance.initialize: Configuration read from " + new File(this.workingDir, this.configString).getAbsolutePath());
		System.out.println("Config? Config! Config: " + config);

		TreeVector statePart = new TreeVector(id, new Vector(x.length*y.length),y.length,x.length);
		this.initialValues.put(id, initialValue);
		statePart.setConstant(initialValue);
		this.state.addChild(statePart);
	}

	public static void main(String[] args) {
		try {
			File pathtoPythonScript = new File("C:\\openda\\featureBranchAlpha\\public\\core\\java\\src\\org\\openda\\noiseModels\\generate_noise_2d.py");
			File runDirectory = pathtoPythonScript.getParentFile();
			Process process = new ProcessBuilder("python", pathtoPythonScript.getAbsolutePath())
				.directory(runDirectory)
				.redirectErrorStream(true)
				.start();

			String output = new String(process.getInputStream().readAllBytes());
			int exitCode = process.waitFor();

			System.out.println(output);
			System.out.println("Exit code: " + exitCode);

			NetcdfDataObject noiseDataObject = new NetcdfDataObject();
			noiseDataObject.initialize(runDirectory, new String[]{"noise2d_out.nc", "true", "false"});
			IExchangeItem exchangeItem = noiseDataObject.getDataObjectExchangeItem("noise2d");
			exchangeItem.getValuesAsDoubles();
		} catch (Exception e) {
			throw new RuntimeException(e);
		}
	}
}
