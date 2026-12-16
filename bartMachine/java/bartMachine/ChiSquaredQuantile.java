package bartMachine;

/**
 * The quantile function (inverse CDF) of the chi-squared distribution, accurate to near machine precision for any
 * degrees of freedom <code>nu</code> &gt; 0, including small <code>nu</code> (about 0.1 to 0.5) where commons-math
 * 2.1's <code>ChiSquaredDistributionImpl.inverseCumulativeProbability</code> is off by up to several-fold (its
 * bracketing solver stops at an absolute accuracy that is larger than the quantile itself).
 * <p>
 * Written for bartMachine from textbook formulas, not ported from any existing implementation:
 * <ul>
 * <li>chi-squared(nu) = 2 * Gamma(nu / 2, 1), so the quantile is 2y where P(nu / 2, y) = p and P(a, y) is the
 *     regularized lower incomplete gamma function;</li>
 * <li>P(a, y) is computed from its power series (Abramowitz and Stegun 6.5.29) when y &lt; a + 1 and from the
 *     continued fraction for Q(a, y) = 1 - P(a, y) (A&amp;S 6.5.31, evaluated with the modified Lentz method)
 *     otherwise, always in log space so that tiny quantiles (1e-40 and smaller) do not underflow;</li>
 * <li>log Gamma comes from Stirling's series (A&amp;S 6.1.40) for arguments of at least 15 and otherwise from the
 *     recurrence Gamma(x + 1) = x Gamma(x) and the power series of log Gamma(1 + z) in z with zeta-function
 *     coefficients (A&amp;S 6.1.33), so that it stays accurate in absolute terms near its zeros at 1 and 2;</li>
 * <li>the equation log P(a, e^t) = log p is solved by Newton's method in t = log y. As a function of t, log P is
 *     increasing and concave (the density of t, proportional to exp(a t - e^t), is log-concave, and integrals of
 *     log-concave densities are log-concave), so Newton's method converges monotonically from any starting point
 *     after at most one step; for small <code>a</code> the function is almost linear in t, so it converges in a
 *     few steps where Newton in y would crawl.</li>
 * </ul>
 * The starting point is the small-y approximation P(a, y) ~ y^a / Gamma(a + 1) when <code>a</code> &lt; 1, and the
 * Wilson-Hilferty approximation otherwise.
 *
 * @author Adam Kapelner
 */
public final class ChiSquaredQuantile {

	private ChiSquaredQuantile(){}

	/** 0.5 * log(2 pi) */
	private static final double HALF_LOG_TWO_PI = 0.918938533204672741780329736406;
	/** Stirling series coefficients B_{2k} / (2k (2k - 1)) for k = 1, ..., 8 */
	private static final double[] STIRLING = {
		1.0 / 12.0, -1.0 / 360.0, 1.0 / 1260.0, -1.0 / 1680.0, 1.0 / 1188.0, -691.0 / 360360.0, 1.0 / 156.0, -3617.0 / 122400.0
	};
	private static final int MAX_SERIES_TERMS = 100000;
	private static final int MAX_NEWTON_STEPS = 200;

	/**
	 * The <code>p</code> quantile of the chi-squared distribution with <code>nu</code> degrees of freedom, i.e. the
	 * same value as R's <code>qchisq(p, nu)</code>.
	 *
	 * @param p		the lower-tail probability, in [0, 1]
	 * @param nu	the degrees of freedom, &gt; 0
	 * @return		the quantile; 0 when p = 0 or when the quantile underflows a double, infinity when p = 1, and NaN
	 * 				for an invalid argument
	 */
	public static double qchisq(double p, double nu) {
		if (Double.isNaN(p) || Double.isNaN(nu) || p < 0 || p > 1 || !(nu > 0) || Double.isInfinite(nu)){
			return Double.NaN;
		}
		if (p == 0){
			return 0;
		}
		if (p == 1){
			return Double.POSITIVE_INFINITY;
		}
		return 2 * gammaQuantileLog(p, nu / 2);
	}

	/** Solves P(a, y) = p for y by Newton's method in t = log y; returns y */
	private static double gammaQuantileLog(double p, double a) {
		double log_p = Math.log(p);
		double lgamma_a = logGamma(a);
		double lgamma_a_plus_1 = logGamma(a + 1);

		double t;
		if (a < 1){
			//P(a, y) ~ y^a / Gamma(a + 1) for small y
			t = (log_p + lgamma_a_plus_1) / a;
			//for p near 1 this overshoots far to the right, which is harmless (see the class comment) but wastes steps
			t = Math.min(t, Math.log(a + 1) + 2);
		} else {
			//Wilson-Hilferty: (X / nu)^(1/3) is approximately normal with mean 1 - 2 / (9 nu) and variance 2 / (9 nu)
			double nu = 2 * a;
			double z = inverseStandardNormal(p);
			double c = 2 / (9 * nu);
			double cube_root = 1 - c + z * Math.sqrt(c);
			double x = cube_root > 0 ? nu * cube_root * cube_root * cube_root : nu * 1e-3;
			t = Math.log(x / 2);
		}

		for (int iter = 0; iter < MAX_NEWTON_STEPS; iter++){
			double[] log_P_and_slope = logLowerRegularizedGammaAndSlope(a, t, lgamma_a, lgamma_a_plus_1);
			double h = log_P_and_slope[0] - log_p;
			double slope = log_P_and_slope[1];
			if (h == 0 || !(slope > 0)){
				break;
			}
			double step = h / slope;
			t -= step;
			if (Math.abs(step) <= 2e-16 * Math.max(1, Math.abs(t))){
				break;
			}
		}
		return Math.exp(t);
	}

	/**
	 * Returns { log P(a, y), d log P(a, y) / d log y } at y = e^t, where the derivative is y * f(y) / P(a, y) with
	 * f the Gamma(a, 1) density.
	 */
	private static double[] logLowerRegularizedGammaAndSlope(double a, double t, double lgamma_a, double lgamma_a_plus_1) {
		double y = Math.exp(t);
		//log of y^a e^(-y) / Gamma(a), i.e. log(y * f(y))
		double log_y_f = a * t - y - lgamma_a;
		double log_P;
		if (y < a + 1){
			//P(a, y) = y^a e^(-y) / Gamma(a + 1) * sum_{n >= 0} y^n / ((a + 1) ... (a + n))
			double term = 1;
			double sum = 1;
			double denom = a;
			for (int n = 1; n < MAX_SERIES_TERMS; n++){
				denom += 1;
				term *= y / denom;
				sum += term;
				if (term < sum * 1e-17){
					break;
				}
			}
			log_P = a * t - y - lgamma_a_plus_1 + Math.log(sum);
		} else {
			//Q(a, y) = y^a e^(-y) / Gamma(a) * 1 / (y + 1 - a - 1 (1 - a) / (y + 3 - a - 2 (2 - a) / (y + 5 - a - ...)))
			double tiny = 1e-300;
			double b = y + 1 - a;
			double c = 1 / tiny;
			double d = 1 / b;
			double frac = d;
			for (int i = 1; i < MAX_SERIES_TERMS; i++){
				double an = -i * (i - a);
				b += 2;
				d = an * d + b;
				if (Math.abs(d) < tiny){
					d = tiny;
				}
				c = b + an / c;
				if (Math.abs(c) < tiny){
					c = tiny;
				}
				d = 1 / d;
				double delta = d * c;
				frac *= delta;
				if (Math.abs(delta - 1) < 1e-16){
					break;
				}
			}
			double Q = Math.exp(log_y_f) * frac;
			log_P = Math.log1p(-Q);
		}
		double slope = Math.exp(log_y_f - log_P);
		return new double[]{log_P, slope};
	}

	/** Euler's constant */
	private static final double EULER_GAMMA = 0.577215664901532860606512090082;
	/** ZETA_MINUS_ONE[k] = zeta(k) - 1 for k = 2, ..., ZETA_TERMS - 1 (entries 0 and 1 unused) */
	private static final int ZETA_TERMS = 64;
	private static final double[] ZETA_MINUS_ONE = new double[ZETA_TERMS];
	static {
		//zeta(k) - 1 = sum_{n = 2}^{N - 1} n^-k plus the Euler-Maclaurin tail sum_{n >= N} n^-k
		//  = N^(1-k) / (k - 1) + N^-k / 2 + sum_j B_{2j} / (2j)! k (k + 1) ... (k + 2j - 2) N^(-k - 2j + 1)
		final int N = 20;
		final double[] bernoulli_over_factorial = {1.0 / 12.0, -1.0 / 720.0, 1.0 / 30240.0, -1.0 / 1209600.0, 1.0 / 47900160.0};
		for (int k = 2; k < ZETA_TERMS; k++){
			double tail = Math.pow(N, 1 - k) / (k - 1) + 0.5 * Math.pow(N, -k);
			double rising = k;
			for (int j = 0; j < bernoulli_over_factorial.length; j++){
				tail += bernoulli_over_factorial[j] * rising * Math.pow(N, -k - 2 * j - 1);
				rising *= (k + 2 * j + 1) * (k + 2 * j + 2);
			}
			double sum = tail;
			for (int n = N - 1; n >= 2; n--){
				sum += Math.pow(n, -k);
			}
			ZETA_MINUS_ONE[k] = sum;
		}
	}

	/**
	 * log Gamma(1 + z) for |z| &lt;= 0.5 from the series log Gamma(1 + z) = -log(1 + z) + z (1 - gamma)
	 * + sum_{k &gt;= 2} (-1)^k (zeta(k) - 1) z^k / k (A&amp;S 6.1.33 rearranged), whose terms shrink like (z / 2)^k. The
	 * result is accurate to a few units in 1e-17 in absolute terms, which a log Gamma computed via Stirling's series is
	 * not near its zeros at 1 and 2.
	 */
	private static double logGamma1pSmall(double z) {
		double sum = 0;
		double z_pow = z * z;
		for (int k = 2; k < ZETA_TERMS; k++){
			double term = ZETA_MINUS_ONE[k] * z_pow / k;
			sum += (k % 2 == 0) ? term : -term;
			if (Math.abs(term) < 1e-18 * Math.max(Math.abs(sum), 1e-300)){
				break;
			}
			z_pow *= z;
		}
		return -Math.log1p(z) + z * (1 - EULER_GAMMA) + sum;
	}

	/** log Gamma(x) for x &gt; 0: Stirling's series for x &gt;= 15, otherwise the recurrence down or up to [0.5, 1.5] and {@link #logGamma1pSmall} */
	static double logGamma(double x) {
		if (x >= 15){
			double inv = 1 / x;
			double inv_sq = inv * inv;
			double series = 0;
			for (int k = STIRLING.length - 1; k >= 0; k--){
				series = series * inv_sq + STIRLING[k];
			}
			series *= inv;
			return (x - 0.5) * Math.log(x) - x + HALF_LOG_TWO_PI + series;
		}
		double shift = 0;
		if (x > 1.5){
			//Gamma(x) = (x - 1) (x - 2) ... (x - m) Gamma(x - m)
			double prod = 1;
			while (x > 1.5){
				x -= 1;
				prod *= x;
			}
			shift = Math.log(prod);
		} else if (x < 0.5){
			//Gamma(x) = Gamma(x + 1) / x
			shift = -Math.log(x);
			x += 1;
		}
		return shift + logGamma1pSmall(x - 1);
	}

	/** A starting value only: Acklam's rational approximation to the standard normal quantile (relative error about 1e-9) */
	private static double inverseStandardNormal(double p) {
		return OpenSourceExtensions.StatUtil.getInvCDF(p);
	}
}
