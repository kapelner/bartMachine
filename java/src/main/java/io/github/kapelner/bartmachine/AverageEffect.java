package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.IntStream;

/**
 * An average causal effect, a row of {@link WrapperModel#tidy(double)} and {@link BcfModel#tidy(double)}.
 *
 * @param term {@code ATE}, {@code ATT} or {@code ATC}
 * @param estimate the posterior mean
 * @param stdError the posterior standard deviation
 * @param confLow the lower end of the credible interval
 * @param confHigh its upper end
 * @param n the number of units averaged
 */
public record AverageEffect(String term, double estimate, double stdError, double confLow, double confHigh, int n) {
    /** R's tidy() of what a causal model says of its average effects. */
    static List<AverageEffect> of(Results s, double confLevel) {
        if (!s.has("att_draws")) {
            throw new IllegalArgumentException("tidy() needs a model that was fitted in this program: a file does not hold the draws of its average effects");
        }
        List<String> terms = List.of("ATE", "ATT", "ATC");
        // the ate_draws of a causal forest are over all units; R summarizes those over the units of its averages
        double[][] draws = {s.get(s.has("averaged_ate_draws") ? "averaged_ate_draws" : "ate_draws"), s.get("att_draws"), s.get("atc_draws")};
        int numDraws = draws[0].length;
        double[] rows = new double[3 * numDraws];
        for (int i = 0; i < rows.length; i++) {
            rows[i] = draws[i % 3][i / 3];
        }
        double[] n = s.get("num_averaged");
        try (Arena arena = Arena.ofConfined()) {
            MemorySegment out = arena.allocate(JAVA_DOUBLE, 12);
            MemorySegment in = arena.allocateFrom(JAVA_DOUBLE, rows);
            Native.call(() -> (int) Native.SUMMARIZE_DRAWS.invokeExact(in, 3, numDraws, confLevel, out));
            double[] v = out.toArray(JAVA_DOUBLE);
            return IntStream.range(0, 3).mapToObj(i -> new AverageEffect(terms.get(i), v[i], v[3 + i], v[6 + i], v[9 + i], (int) n[i])).toList();
        }
    }

    /** R's augment() of what fitting a causal model gave. */
    static Map<String, double[]> augment(Results fit, double[] treatment) {
        if (!fit.has("mu_0")) {
            throw new IllegalArgumentException("augment() needs a model that was fitted in this program: a loaded model does not know its training rows");
        }
        double[] mu0 = fit.get("mu_0"), mu1 = fit.get("mu_1"), fitted = new double[mu0.length];
        if (treatment.length != mu0.length) {
            throw new IllegalArgumentException("the treatment has " + treatment.length + " values, the training data " + mu0.length + " rows");
        }
        for (int i = 0; i < fitted.length; i++) {
            fitted[i] = treatment[i] == 1 ? mu1[i] : mu0[i];
        }
        Map<String, double[]> out = new LinkedHashMap<>();
        out.put("treatment", treatment.clone());
        out.put("fitted", fitted);
        out.put("mu_0", mu0);
        out.put("mu_1", mu1);
        out.put("cate", fit.get("cate_mean"));
        for (String name : List.of("cate_sd", "cate_lower", "cate_upper", "flagged")) {
            out.put(name, fit.get(name));
        }
        return out;
    }
}
