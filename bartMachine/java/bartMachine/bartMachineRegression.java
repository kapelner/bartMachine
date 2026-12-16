package bartMachine;

import java.io.Serializable;

/**
 * The class that is instantiated to build a Regression BART model
 * 
 * @author Adam Kapelner and Justin Bleich
 *
 */
@SuppressWarnings("serial")
public class bartMachineRegression extends bartMachine_i_prior_cov_spec implements Serializable{

	/**
	 * Fixed to the value Java computed for this class in bartMachine 1.4.4, so models saved with serialize = TRUE
	 * by 1.4.4 or later still load. Never change it: see the note in {@link Classifier}.
	 */
	private static final long serialVersionUID = 2510288596437380861L;
	
	/**
	 * Constructs the BART classifier for regression.
	 */
	public bartMachineRegression() {		
		super();
	}


}
