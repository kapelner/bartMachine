package OpenSourceExtensions;


/**
 * Utility routines for standard normal calculations used by both regression and
 * classification code.
 *
 * @author Sherali Karimov (sherali.karimov@proxima-tech.com)
 */
public class StatUtil
{
/* ********************************************
 * Original algorythm and Perl implementation can
 * be found at:
 * http://www.math.uio.no/~jacklam/notes/invnorm/index.html
 * Author:
 *  Peter John Acklam
 *  jacklam@math.uio.no
 * ****************************************** */
  private static final double P_LOW  = 0.02425D;
  private static final double P_HIGH = 1.0D - P_LOW;

  // Coefficients in rational approximations.
  private static final double ICDF_A[] =
  { -3.969683028665376e+01,  2.209460984245205e+02,
    -2.759285104469687e+02,  1.383577518672690e+02,
    -3.066479806614716e+01,  2.506628277459239e+00 };

  private static final double ICDF_B[] =
  { -5.447609879822406e+01,  1.615858368580409e+02,
    -1.556989798598866e+02,  6.680131188771972e+01,
    -1.328068155288572e+01 };

  private static final double ICDF_C[] =
  { -7.784894002430293e-03, -3.223964580411365e-01,
    -2.400758277161838e+00, -2.549732539343734e+00,
    4.374664141464968e+00,  2.938163982698783e+00 };

  private static final double ICDF_D[] =
  { 7.784695709041462e-03,  3.224671290700398e-01,
    2.445134137142996e+00,  3.754408661907416e+00 };

  public static double getInvCDF(double d)
  {
	    /////kludge!!!
		if (d == 0) {
			d = d + 1e-14;
		} 
		if (d == 1) {
			d = d - 1e-14;
		}	  
    // Define break-points.
    // variable for result
    double z = 0;

    if(d == 0) z = Double.NEGATIVE_INFINITY;
    else if(d == 1) z = Double.POSITIVE_INFINITY;
    else if(Double.isNaN(d) || d < 0 || d > 1) z = Double.NaN;

    // Rational approximation for lower region:
    else if( d < P_LOW )
    {
      double q  = Math.sqrt(-2*Math.log(d));
      z = (((((ICDF_C[0]*q+ICDF_C[1])*q+ICDF_C[2])*q+ICDF_C[3])*q+ICDF_C[4])*q+ICDF_C[5]) / ((((ICDF_D[0]*q+ICDF_D[1])*q+ICDF_D[2])*q+ICDF_D[3])*q+1);
    }

    // Rational approximation for upper region:
    else if ( P_HIGH < d )
    {
      double q  = Math.sqrt(-2*Math.log(1-d));
      z = -(((((ICDF_C[0]*q+ICDF_C[1])*q+ICDF_C[2])*q+ICDF_C[3])*q+ICDF_C[4])*q+ICDF_C[5]) / ((((ICDF_D[0]*q+ICDF_D[1])*q+ICDF_D[2])*q+ICDF_D[3])*q+1);
    }
   // Rational approximation for central region:
    else
    {
      double q = d - 0.5D;
      double r = q * q;
      z = (((((ICDF_A[0]*r+ICDF_A[1])*r+ICDF_A[2])*r+ICDF_A[3])*r+ICDF_A[4])*r+ICDF_A[5])*q / (((((ICDF_B[0]*r+ICDF_B[1])*r+ICDF_B[2])*r+ICDF_B[3])*r+ICDF_B[4])*r+1);
    }
	if (Double.isInfinite(z) || Double.isNaN(z)) {
		System.err.println("getInvCDF(" + d + ") is infinite or NaN");
	}    
    return z;
  }

  /**
   * Standard normal cumulative probability, clamped to [1e-14, 1 - 1e-14]. It is computed with Cody's (1969) rational
   * Chebyshev approximations, the algorithm of R's <code>pnorm</code> (lower tail), which agree with the incomplete-gamma
   * evaluation of <code>Erf.erf</code> used before version 1.4.5 to within a few ulps and are about 10 times faster.
   */
	public static double normal_cdf(double x) {
	    double p = pnorm_cody(x);
	    if (Double.isNaN(p)) {
	        return Double.NaN;
	    }
	    //keep probabilities away from 0 and 1 (before 1.4.5, Erf.erf's cancellation made the tails exactly 0 or 1)
	    if (p < 1e-14) {
	        return 1e-14;
	    }
	    if (p > 1 - 1e-14) {
	        return 1 - 1e-14;
	    }
	    return p;
	}

	private static final double[] CODY_A = {2.2352520354606839287, 161.02823106855587881, 1067.6894854603709582, 18154.981253343561249, 0.065682337918207449113};
	private static final double[] CODY_B = {47.20258190468824187, 976.09855173777669322, 10260.932208618978205, 45507.789335026729956};
	private static final double[] CODY_C = {0.39894151208813466764, 8.8831497943883759412, 93.506656132177855979, 597.27027639480026226, 2494.5375852903726711, 6848.1904505362823326, 11602.651437647350124, 9842.7148383839780218, 1.0765576773720192317e-8};
	private static final double[] CODY_D = {22.266688044328115691, 235.38790178262499861, 1519.377599407554805, 6485.558298266760755, 18615.571640885098091, 34900.952721145977266, 38912.003286093271411, 19685.429676859990727};
	private static final double[] CODY_P = {0.21589853405795699, 0.1274011611602473639, 0.022235277870649807, 0.001421619193227893466, 2.9112874951168792e-5, 0.02307344176494017303};
	private static final double[] CODY_Q = {1.28426009614491121, 0.468238212480865118, 0.0659881378689285515, 0.00378239633202758244, 7.29751555083966205e-5};
	private static final double M_SQRT_32 = 5.656854249492380195206754896838;
	private static final double M_1_SQRT_2PI = 0.398942280401432677939946059934;

	/**
	 * The standard normal lower-tail probability by Cody's (1969) algorithm, as in R's <code>pnorm_both</code> (nmath/pnorm.c)
	 * with <code>i_tail = 0</code> and <code>log_p = FALSE</code>.
	 */
	static double pnorm_cody(double x) {
		if (Double.isNaN(x)) {
			return Double.NaN;
		}
		double y = Math.abs(x);
		double xsq, xnum, xden, temp, del, cum;
		if (y <= 0.67448975) { //|x| <= qnorm(3/4)
			if (y > 1.11e-16) {
				xsq = x * x;
				xnum = CODY_A[4] * xsq;
				xden = xsq;
				for (int i = 0; i < 3; i++) {
					xnum = (xnum + CODY_A[i]) * xsq;
					xden = (xden + CODY_B[i]) * xsq;
				}
			} else {
				xnum = xden = 0.0;
			}
			temp = x * (xnum + CODY_A[3]) / (xden + CODY_B[3]);
			return 0.5 + temp;
		}
		if (y <= M_SQRT_32) { //qnorm(3/4) < |x| <= sqrt(32)
			xnum = CODY_C[8] * y;
			xden = y;
			for (int i = 0; i < 7; i++) {
				xnum = (xnum + CODY_C[i]) * y;
				xden = (xden + CODY_D[i]) * y;
			}
			temp = (xnum + CODY_C[7]) / (xden + CODY_D[7]);
			xsq = ((long) (y * 16)) / 16.0;
			del = (y - xsq) * (y + xsq);
			cum = Math.exp(-xsq * xsq * 0.5) * Math.exp(-del * 0.5) * temp;
			return x > 0 ? 1 - cum : cum;
		}
		//|x| > sqrt(32): beyond about 38.5 the exponentials underflow and the probability is exactly 0 or 1
		xsq = 1.0 / (x * x);
		xnum = CODY_P[5] * xsq;
		xden = xsq;
		for (int i = 0; i < 4; i++) {
			xnum = (xnum + CODY_P[i]) * xsq;
			xden = (xden + CODY_Q[i]) * xsq;
		}
		temp = xsq * (xnum + CODY_P[4]) / (xden + CODY_Q[4]);
		temp = (M_1_SQRT_2PI - temp) / y;
		xsq = ((long) (x * 16)) / 16.0;
		del = (x - xsq) * (x + xsq);
		cum = Math.exp(-xsq * xsq * 0.5) * Math.exp(-del * 0.5) * temp;
		return x > 0 ? 1 - cum : cum;
	}
}
