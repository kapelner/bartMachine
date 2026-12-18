package io.github.kapelner.bartmachine;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_DOUBLE;
import static java.lang.foreign.ValueLayout.JAVA_INT;

import java.lang.foreign.Arena;
import java.lang.foreign.MemoryLayout.PathElement;
import java.lang.foreign.MemorySegment;
import java.util.ArrayList;
import java.util.List;

/** Settings to compare by {@link Bart#crossValidate}. What a grid does not name keeps its value in the {@link BartOptions}. */
public final class Grid {
    private static final List<String> NAMES = List.of("k", "q", "nu", "alpha", "num_trees");
    private final List<double[]> points;
    private final boolean[] given;

    private Grid(List<double[]> points, boolean[] given) {
        this.points = points;
        this.given = given;
    }

    /**
     * Starts a grid with every combination of the values that the builder gets.
     *
     * @return a builder
     */
    public static Builder builder() {
        return new Builder();
    }

    /**
     * The points of several grids, in their order, as one grid. Points that differ only in {@code nu} and {@code q} share their models when they are in
     * one grid (as in R's {@code bartMachineCV}), so the errors of a point can depend on the other points of its grid: R's default grid for regression,
     * with the pairs (3, 0.9), (3, 0.99) and (10, 0.75) of {@code nu} and {@code q}, is three grids made one.
     *
     * @param grids grids that all set the same settings
     * @return the grid
     */
    public static Grid concat(Grid... grids) {
        if (grids.length == 0) {
            throw new IllegalArgumentException("there are no grids");
        }
        List<double[]> points = new ArrayList<>();
        for (Grid g : grids) {
            if (!java.util.Arrays.equals(g.given, grids[0].given)) {
                throw new IllegalArgumentException("the grids must set the same settings");
            }
            points.addAll(g.points);
        }
        return new Grid(List.copyOf(points), grids[0].given.clone());
    }

    /**
     * The number of points.
     *
     * @return the number of points
     */
    public int size() {
        return points.size();
    }

    /**
     * The options at a point.
     *
     * @param point from 0
     * @param base the options that the others come from
     * @return the options with the settings of the point
     */
    public BartOptions at(int point, BartOptions base) {
        double[] v = points.get(point);
        BartOptions.Builder out = base.toBuilder();
        if (given[0]) {
            out.k(v[0]);
        }
        if (given[1]) {
            out.q(v[1]);
        }
        if (given[2]) {
            out.nu(v[2]);
        }
        if (given[3]) {
            out.alpha(v[3]);
        }
        if (given[4]) {
            out.numTrees((int) v[4]);
        }
        return out.build();
    }

    /** A bart_grid */
    MemorySegment forCall(Arena arena) {
        MemorySegment out = arena.allocate(Native.GRID);
        out.set(JAVA_INT, 0, size());
        for (int s = 0; s < NAMES.size(); s++) {
            if (given[s]) {
                int at = s;
                double[] values = points.stream().mapToDouble(v -> v[at]).toArray();
                MemorySegment array = NAMES.get(s).equals("num_trees")
                        ? arena.allocateFrom(JAVA_INT, points.stream().mapToInt(v -> (int) v[at]).toArray())
                        : arena.allocateFrom(JAVA_DOUBLE, values);
                out.set(ADDRESS, Native.GRID.byteOffset(PathElement.groupElement(NAMES.get(s))), array);
            }
        }
        return out;
    }

    /** Takes the values to combine. */
    public static final class Builder {
        private final double[][] values = new double[NAMES.size()][];

        private Builder() {}

        private Builder set(int setting, double[] v) {
            if (v.length == 0) {
                throw new IllegalArgumentException("a setting of the grid has no values");
            }
            values[setting] = v.clone();
            return this;
        }

        /**
         * Values of {@link BartOptions#k()}.
         *
         * @param k the values
         * @return this builder
         */
        public Builder k(double... k) {
            return set(0, k);
        }

        /**
         * Values of {@link BartOptions#q()}.
         *
         * @param q the values
         * @return this builder
         */
        public Builder q(double... q) {
            return set(1, q);
        }

        /**
         * Values of {@link BartOptions#nu()}.
         *
         * @param nu the values
         * @return this builder
         */
        public Builder nu(double... nu) {
            return set(2, nu);
        }

        /**
         * Values of {@link BartOptions#alpha()}.
         *
         * @param alpha the values
         * @return this builder
         */
        public Builder alpha(double... alpha) {
            return set(3, alpha);
        }

        /**
         * Values of {@link BartOptions#numTrees()}.
         *
         * @param numTrees the values
         * @return this builder
         */
        public Builder numTrees(int... numTrees) {
            return set(4, java.util.Arrays.stream(numTrees).asDoubleStream().toArray());
        }

        /**
         * The grid: every combination. In the order k, q, nu, alpha, numTrees, the last setting changes fastest.
         *
         * @return the grid
         */
        public Grid build() {
            List<double[]> points = new ArrayList<>();
            points.add(new double[NAMES.size()]);
            boolean[] given = new boolean[NAMES.size()];
            for (int s = 0; s < values.length; s++) {
                if (values[s] == null) {
                    continue;
                }
                given[s] = true;
                List<double[]> longer = new ArrayList<>();
                for (double[] point : points) {
                    for (double v : values[s]) {
                        double[] next = point.clone();
                        next[s] = v;
                        longer.add(next);
                    }
                }
                points = longer;
            }
            return new Grid(List.copyOf(points), given);
        }
    }
}
