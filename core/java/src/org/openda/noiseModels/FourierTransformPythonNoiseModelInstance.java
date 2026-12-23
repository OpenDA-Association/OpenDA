package org.openda.noiseModels;

import org.openda.blackbox.config.BBUtils;
import org.openda.exchange.dataobjects.NetcdfDataObject;
import org.openda.exchange.dataobjects.NetcdfUtils;
import org.openda.exchange.timeseries.TimeUtils;
import org.openda.interfaces.*;
import org.openda.utils.*;
import org.openda.utils.io.FileBasedModelState;

import java.io.*;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.text.ParseException;
import java.text.SimpleDateFormat;
import java.util.HashMap;
import java.util.Map;

public class FourierTransformPythonNoiseModelInstance extends Instance implements IStochModelInstance {

	private static final String NOISE_FILE_NAME = "noise2d.nc";
	private static final String NOISE_INPUT_FILE_NAME = "noise2d_input.nc";
	private static final SimpleDateFormat debugDateFormat = new SimpleDateFormat("yyyyMMddHHmmssSSS");
	protected Map<String, IExchangeItem> outputSeries = new HashMap<>();
	protected Map<String, Double> initialValues = new HashMap<>();
	protected HashMap<String, Double> pars = new HashMap<String, Double>();
	protected int timeStep;
	protected TreeVector state = null;
	protected double t;
	protected static int nextInstanceNumber = 1;
	protected int thisInstanceNumber = 0;
	protected boolean saveStateToFile = false;
	protected java.util.Vector<String> stochParNames = new java.util.Vector<String>();
	protected StochVector stochPars = null;
	protected ITime timeHorizon = null;
	private SpectralNoisePythonModelInstanceConfigReader config;
	private NetcdfDataObject noiseDataObject;
	private final File pathtoPythonScript = new File("c:\\openda\\master\\public\\core\\java\\src\\org\\openda\\noiseModels\\generate_noise_2d.py");;

	public FourierTransformPythonNoiseModelInstance() {
	}

	public FourierTransformPythonNoiseModelInstance(ITime timeHorizon) {
		if (timeHorizon != null) {
			this.timeHorizon = new Time(timeHorizon);
		}
	}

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

	public IVector getParameters() {
		IVector result = new Vector(this.stochParNames.size());
		for (int i = 0; i < this.stochParNames.size(); i++) {
			result.setValue(i, pars.get(stochParNames.get(i)));
		}
		return result;
	}

	public void setParameters(IVector parameters) {
		int n = parameters.getSize();
		if (n != stochParNames.size())
			throw new java.lang.RuntimeException("setParameters size mismatch");
		for (int i = 0; i < this.stochParNames.size(); i++) {
			// check validity of parameters omega>0 and t_damp>0;
			pars.put(stochParNames.get(i), Math.max(parameters.getValue(i), 0.0));
		}
	}

	public void axpyOnParameters(double alpha, IVector vector) {
		IVector temp = this.getParameters();
		temp.axpy(alpha, vector); //do axpy on parameters as axplicit Vector-object
		this.setParameters(temp);
		// nothing special in this model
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
		return outputSeries.get(exchangeItemID);
	}

	public ITime getTimeHorizon() {
		// TODO: get from config file reader
		Time timeHorizon = new Time(this.pars.get("t_start"), this.pars.get("t_stop"));
		timeHorizon.setStep(this.pars.get("t_step"));
		return timeHorizon;
	}

	@Override
	public ITime getCurrentTime() {
		return new Time(this.t);
	}

	@Override
	public void compute(ITime targetTime) {
		System.out.println("FourierTransformPythonNoiseModelInstance.compute: currentTime=" + t);
		System.out.println("FourierTransformPythonNoiseModelInstance.compute: targetTime=" + targetTime);
		double endTime = targetTime.getMJD();
		timeHorizon = new Time(t, endTime);
		System.out.println("FourierTransformPythonNoiseModelInstance.compute: timehorizon=" + timeHorizon);
		config.setTimeHorizon(timeHorizon);
		Path path = new File(this.workingDir, "noise2d_config.ini").toPath();
		config.writeNoiseIni(path, NOISE_INPUT_FILE_NAME);
		noiseDataObject.finish();
		try {
			noiseDataObject = new NetcdfDataObject();
			File runDir = path.getParent().toFile();
			File noiseFromPython = new File(runDir, NOISE_FILE_NAME);
			File noiseFromOpenDA = new File(runDir, NOISE_INPUT_FILE_NAME);
			Files.copy(noiseFromPython.toPath(), noiseFromOpenDA.toPath(), StandardCopyOption.REPLACE_EXISTING);
			IGridTimeSeriesExchangeItem exchangeItem = getExchangeItemFromPythonRun(path, noiseDataObject, runDir);
			System.out.println("FourierTransformPythonNoiseModelInstance.compute: Time info from exchange item: " + exchangeItem.getTimeInfo());
			String debugDateString = debugDateFormat.format(System.currentTimeMillis());
			File debugNoiseFile = new File(runDir, "noise2d_" + thisInstanceNumber + "_" + debugDateString + ".nc");
			Files.copy(noiseFromPython.toPath(), debugNoiseFile.toPath(), StandardCopyOption.REPLACE_EXISTING);
			outputSeries.put(exchangeItem.getId(), exchangeItem);
			state.setValues(exchangeItem.getValuesAsDoublesForSingleTimeIndex(exchangeItem.getTimes().length - 1));
		} catch (IOException | InterruptedException e) {
			throw new RuntimeException(e);
		}
		t = endTime;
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

	public class savedState implements IModelState {
		boolean coldStart = false;
		double time = -1;
		int timestep = -1;
		IVector state = null;

		public void savePersistentState(File file) {
			try {
				FileWriter out = new FileWriter(file);
				// save state vector
				Vector tempVec = new Vector(this.state); //TODO create a more readable restart file
				int n = this.state.getSize() + 1;
				String line = "x=" + tempVec.toString(n);
				out.write(line + "\n");
				if (this.coldStart) {
					out.write("COLD_START\n");
				} else {
					// save time
					line = "t=" + this.time;
					out.write(line + "\n");
					// save timestep
					line = "timestep=" + this.timestep;
					out.write(line + "\n");
				}

				out.close();
			} catch (IOException e) {
				throw new RuntimeException("Could not create state file " + file.getAbsolutePath());
			}
		}
	}

	public IModelState saveInternalState() {
		FourierTransformPythonNoiseModelInstance.savedState saveState = new FourierTransformPythonNoiseModelInstance.savedState();
		if (this.timeStep == -1) {
			saveState.coldStart = true;
		} else {
			saveState.coldStart = false;
		}
		saveState.time = this.t;
		saveState.timestep = this.timeStep;
		saveState.state = this.state.clone();
		return saveState;
	}

	public void restoreInternalState(IModelState savedInternalState) {
		FourierTransformPythonNoiseModelInstance.savedState saveState = (FourierTransformPythonNoiseModelInstance.savedState) savedInternalState;
		// ODA-615 Give error message on ArrayIndexOutOfBoundsException when restoring internal state in OpenDA in FEWS
		try {
			this.state.setValues(saveState.state.getValues());
		} catch (ArrayIndexOutOfBoundsException e) {
			if (state.getValues().length != saveState.state.getValues().length) {
				String message = "State '" + state.getId() + "' does not have the same size " + state.getValues().length + " as saved state size " + saveState.state.getValues().length;
				Results.putProgression(message);
				throw new RuntimeException(message, e);
			}
			throw new RuntimeException("Array out of bounds exception when restoring internal state", e);
		}
		if (saveState.coldStart) {
			//if cold state start, then always start at the startTime of the timeHorizon.
			this.timeStep = 0;
			this.t = this.pars.get("t_start");
		} else {
			this.timeStep = saveState.timestep;
			this.t = saveState.time;
		}
	}

	public void releaseInternalState(IModelState savedInternalState) {
		if (this.saveStateToFile) {
			FileBasedModelState modelState = (FileBasedModelState) savedInternalState;
			modelState.releaseState(this.workingDir);
		} else {
			MapsNoiseModelInstance.savedState saveState = (MapsNoiseModelInstance.savedState) savedInternalState;
			saveState.coldStart = false;
			saveState.time = -1;
			saveState.timestep = -1;
			saveState.state = null;
		}
	}

	public IModelState loadPersistentState(File persistentStateFile) {
		Vector x = null;
		boolean coldStart = false;
		double t = 0.0;
		int timestep = 0;
		try {
			if (!persistentStateFile.exists()) {
				throw new RuntimeException("Could not find file for saved state:" + persistentStateFile.toString());
			}
			// read state and time from file
			FileReader fileReader = new FileReader(persistentStateFile);
			BufferedReader buff = new BufferedReader(fileReader);
			// Read and parse first line
			String line = buff.readLine();
			String[] keyValuePair = line.split("="); // expect eg x=[1.0,2.0,3.0]
			x = new Vector(keyValuePair[1]);

			// Read and parse second line
			line = buff.readLine();
			if (line != null && BBUtils.isColdStart(line.trim())) {
				coldStart = true;
				t = -1;
				timestep = -1;
			} else {
				keyValuePair = line.split("="); // expect eg t=1.0
				t = Double.parseDouble(keyValuePair[1]);
				// Read and parse third line
				line = buff.readLine();
				keyValuePair = line.split("="); // expect eg timestep=3
				timestep = Integer.parseInt(keyValuePair[1]);
			}

			buff.close();
		} catch (IOException e) {
			Results.putMessage("Exception: " + e.getMessage());
			throw new RuntimeException("Error reading restart file for model: " + persistentStateFile.getAbsolutePath());
		}
		// set state and time
		FourierTransformPythonNoiseModelInstance.savedState saveState = new FourierTransformPythonNoiseModelInstance.savedState();
		saveState.coldStart = coldStart;
		saveState.time = t;
		saveState.timestep = timestep;
		saveState.state = x;
		return saveState;
	}

	@Override
	public File getModelRunDir() {
		return null;
	}

	@Override
	public String[] getExchangeItemIDs() {
		// TODO EP
		return new String[0];
	}

	@Override
	public String[] getExchangeItemIDs(IExchangeItem.Role role) {
		// TODO EP
		return new String[0];
	}

	@Override
	public IExchangeItem getDataObjectExchangeItem(String exchangeItemID) {
		return outputSeries.get(exchangeItemID);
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
		// This already writes to file
		config = new SpectralNoisePythonModelInstanceConfigReader(new File(this.workingDir, this.configString));

		// Time settings from the config; start/stop/step from an external timeHorizon take precedence (as in MapsNoiseModelInstance)
		double startTime;
		double endTime;
		double incrementTime;
		try {
			startTime = TimeUtils.date2Mjd(config.getStartTime());
			endTime = TimeUtils.date2Mjd(config.getStopTime());
		} catch (ParseException e) {
			throw new RuntimeException("Problem parsing start/stop time from " + this.configString, e);
		}
		incrementTime = config.getDt() / (24.0 * 60.0 * 60.0 * 1000.0); // dt is in milliseconds

		this.pars.put("t_start", startTime);
		this.pars.put("t_step", incrementTime);
		this.pars.put("t_stop", endTime);
		this.t = timeHorizon.getBeginTime().getMJD();
		this.timeStep = 0;

		System.out.println("FourierTransformPythonNoiseModelInstance.initialize: timehorizon=" + timeHorizon);
		config.setTimeHorizon(timeHorizon); // set time horizon in config reader for later use in getExchangeItemFromPythonRun()
		Path path = new File(this.workingDir, "noise2d_config.ini").toPath();
		config.writeNoiseIni(path, "None"); // write noise ini file for python script
		// Read x and y like MapsNoiseModel
		try {
			noiseDataObject = new NetcdfDataObject();
			IGridTimeSeriesExchangeItem exchangeItemFromPythonRun = getExchangeItemFromPythonRun(path, noiseDataObject, path.getParent().toFile());
			ITimeInfo timeInfo = exchangeItemFromPythonRun.getTimeInfo();
			System.out.println("FourierTransformPythonNoiseModelInstance.initialize: Time info from exchange item: " + timeInfo);
			outputSeries.put(exchangeItemFromPythonRun.getId(), exchangeItemFromPythonRun);
			double[] x = config.getXArray();
			double[] y = config.getYArray();

			double initialValue = config.getInitialValue();
			TreeVector statePart = new TreeVector("state", new Vector(x.length * y.length), y.length, x.length);
			this.initialValues.put(config.getId(), initialValue);
			//exchangeItemFromPythonRun.setValues(initialValue);
			statePart.setValues(exchangeItemFromPythonRun.getValuesAsDoublesForSingleTimeIndex(0));
			this.state = new TreeVector("state");
			this.state.addChild(statePart);
		} catch (IOException | InterruptedException e) {
			throw new RuntimeException(e);
		}


	}

/*	public static void main(String[] args) {
		try {
			//File pathtoPythonScript = new File("C:\\openda\\featureBranchAlpha\\public\\core\\java\\src\\org\\openda\\noiseModels\\generate_noise_2d.py");
			Path path = new File(this.workingDir, "noise2d_config.ini").toPath();
			IExchangeItem exchangeItem = getExchangeItemFromPythonRun(path);
			double[] newValues = exchangeItem.getValuesAsDoubles();
			System.out.println("New values from NetCDF: " + java.util.Arrays.toString(newValues));
		} catch (Exception e) {
			throw new RuntimeException(e);
		}
	}*/

	private IGridTimeSeriesExchangeItem getExchangeItemFromPythonRun(Path path, NetcdfDataObject noiseDataObject, File runDir) throws IOException, InterruptedException {
		Process process = new ProcessBuilder("python", pathtoPythonScript.getAbsolutePath(), path.toAbsolutePath().toString())
			.directory(runDir)
			.redirectErrorStream(true)
			.start();

		String output = new String(process.getInputStream().readAllBytes());
		int exitCode = process.waitFor();

		System.out.println(output);
		System.out.println("Exit code: " + exitCode);

		noiseDataObject.initialize(runDir, new String[]{NOISE_FILE_NAME, "true", "false", NetcdfUtils.NETCDF_FORMAT + "=NETCDF4"});
		return (IGridTimeSeriesExchangeItem) noiseDataObject.getDataObjectExchangeItem("noise");
	}
}
