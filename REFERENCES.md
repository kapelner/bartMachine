# References

This is the master bibliography for the bartMachine project. It lists every academic work cited in the project's
documentation: the markdown files (mainly `ROADMAP.md` and `bartMachine/NEWS.md`), the package's roxygen comments
and `man/*.Rd` pages, `inst/CITATION`, and the vignette (`bartMachine/vignettes/bartMachine.Rnw`, the JSS paper).
Other files cite works by author and year and point here for the full entry.

Every entry was checked on 2026-12-16 against Crossref (journal articles and books), the arXiv API (preprints), or
the publisher's page (PMLR, JMLR, TMLR, R News). Each DOI was confirmed to resolve to the work listed. Preprints use
the arXiv DOI form `10.48550/arXiv.<id>`. When a paper appeared online before its print issue, the year is the print
year. Works with no DOI are marked "(no DOI)" and given a stable official URL.

"Cited in" uses these short names: **roadmap** = `ROADMAP.md`; **vignette** = `bartMachine/vignettes/bartMachine.Rnw`;
**Rd** = roxygen comments in `bartMachine/R/*.R` and the generated `bartMachine/man/*.Rd`; **NEWS** =
`bartMachine/NEWS.md`; **CITATION** = `bartMachine/inst/CITATION`.

## Literature

- Alam, E. & Linero, A. R. (2025). A unified Bayesian nonparametric framework for ordinal, survival, and density
  regression using the complementary log-log link. arXiv:2502.00606. https://doi.org/10.48550/arXiv.2502.00606
  — Cited in: roadmap, vignette.
- Albert, J. H. & Chib, S. (1993). Bayesian analysis of binary and polychotomous response data. *Journal of the
  American Statistical Association*, 88(422), 669–679. https://doi.org/10.1080/01621459.1993.10476321
  — Cited in: vignette.
- Alpay, A. & Heuveline, V. (2026). AdaptiveCpp Portable CUDA: a SYCL-compatible CUDA compiler for CPUs and GPUs from
  multiple vendors. In *Proceedings of the International Workshop on OpenCL and SYCL (IWOCL 2026)*, article 1, 1–12.
  https://doi.org/10.1145/3811257.3811262 — Cited in: roadmap, vignette.
- Basu, T., Leisen, F., Villa, C. & Wilson, K. (2025). Conditional copula models using loss-based Bayesian additive
  regression trees. arXiv:2512.11427. https://doi.org/10.48550/arXiv.2512.11427 — Cited in: roadmap.
- Battiston, M. & Luo, Y. (2026). An infinite BART model. *Statistics and Computing*, 36(6), 244.
  https://doi.org/10.1007/s11222-026-11006-4 (preprint arXiv:2511.20087) — Cited in: roadmap.
- Bergstra, J. & Bengio, Y. (2012). Random search for hyper-parameter optimization. *Journal of Machine Learning Research*,
  13, 281–305. https://jmlr.org/papers/v13/bergstra12a.html (no DOI) — Cited in: vignette, Rd.
- Besag, J. & Clifford, P. (1991). Sequential Monte Carlo p-values. *Biometrika*, 78(2), 301–304.
  https://doi.org/10.1093/biomet/78.2.301 — Cited in: NEWS, vignette, Rd.
- Blattenberger, G. & Fowles, R. (2014). Avalanche forecasting: using Bayesian additive regression trees (BART). In
  *Demand for Communications Services – Insights and Perspectives* (The Economics of Information, Communication, and
  Entertainment), pp. 211–227. Springer. https://doi.org/10.1007/978-1-4614-7993-2_11 — Cited in: vignette.
- Bleich, J. & Kapelner, A. (2014). Bayesian additive regression trees with parametric models of heteroskedasticity.
  arXiv:1402.5397. https://doi.org/10.48550/arXiv.1402.5397 — Cited in: roadmap.
- Bleich, J., Kapelner, A., George, E. I. & Jensen, S. T. (2014). Variable selection for BART: an application to gene
  regulation. *Annals of Applied Statistics*, 8(3), 1750–1781. https://doi.org/10.1214/14-AOAS755 (preprint
  arXiv:1310.4887, first titled "Variable selection inference for Bayesian additive regression trees") — Cited in:
  roadmap, vignette, Rd (as "Bleich et al. (2013)").
- Breiman, L. (2001). Statistical modeling: the two cultures (with comments and a rejoinder by the author).
  *Statistical Science*, 16(3), 199–231. https://doi.org/10.1214/ss/1009213726 — Cited in: vignette.
- Chipman, H. A., George, E. I. & McCulloch, R. E. (2010). BART: Bayesian additive regression trees. *Annals of
  Applied Statistics*, 4(1), 266–298. https://doi.org/10.1214/09-AOAS285 — Cited in: roadmap, vignette, Rd.
- Chipman, H. A., George, E. I., McCulloch, R. E. & Shively, T. S. (2022). mBART: multidimensional monotone BART.
  *Bayesian Analysis*, 17(2), 515–544. https://doi.org/10.1214/21-BA1259 — Cited in: roadmap.
- Chopin, N. (2011). Fast simulation of truncated Gaussian distributions. *Statistics and Computing*, 21(2), 275–288.
  https://doi.org/10.1007/s11222-009-9168-1 — Cited in: roadmap, FINISHED.
- Cody, W. J. (1969). Rational Chebyshev approximations for the error function. *Mathematics of Computation*,
  23(107), 631–637. https://doi.org/10.1090/S0025-5718-1969-0247736-4 — Cited in: NEWS.
- Damien, P., Dellaportas, P., Polson, N. G. & Stephens, D. A. (Eds.) (2013). *Bayesian Theory and Applications*.
  Oxford University Press. https://doi.org/10.1093/acprof:oso/9780199695607.001.0001 — Cited in: vignette.
- Deng, R., Chakraborty, B., Chen, R. & Tan, Y. S. (2026). BFTS: Thompson sampling with Bayesian additive regression
  trees. arXiv:2602.07767. https://doi.org/10.48550/arXiv.2602.07767 — Cited in: roadmap.
- Deshpande, S. K. (2025). flexBART: flexible Bayesian regression trees with categorical predictors. *Journal of
  Computational and Graphical Statistics*, 34(3), 1117–1126. https://doi.org/10.1080/10618600.2024.2431072
  — Cited in: roadmap, vignette.
- Ding, Y. & Simonoff, J. S. (2010). An investigation of missing data methods for classification trees applied to
  binary response data. *Journal of Machine Learning Research*, 11, 131–170.
  https://jmlr.org/papers/v11/ding10a.html (no DOI) — Cited in: vignette.
- Eliashberg, J., Hui, S. K. & Zhang, Z. J. (2010). Green-lighting movie scripts: revenue forecasting and risk
  management. Working paper, The Wharton School, University of Pennsylvania (dated 6 May 2010).
  https://www.stern.nyu.edu/sites/default/files/assets/documents/uat_024238.pdf (no DOI). Later published as
  Eliashberg, J., Hui, S. K. & Zhang, Z. J. (2014). Assessing box office performance using movie scripts: a
  kernel-based approach. *IEEE Transactions on Knowledge and Data Engineering*, 26(11), 2639–2648.
  https://doi.org/10.1109/TKDE.2014.2306681 — Cited in: vignette (as a 2010 Ph.D. thesis by Eliashberg alone).
- Fischer, S. F., Harutyunyan, L., Feurer, M. & Bischl, B. (2023). OpenML-CTR23 – a curated tabular regression
  benchmarking suite. In *AutoML Conference 2023 (Workshop)*. https://www.openml.org/s/353 (no DOI) — Cited in:
  vignette.
- Friedman, J. H. (1991). Multivariate adaptive regression splines. *Annals of Statistics*, 19(1), 1–67.
  https://doi.org/10.1214/aos/1176347963 — Cited in: vignette.
- Friedman, J. H. (2001). Greedy function approximation: a gradient boosting machine. *Annals of Statistics*, 29(5),
  1189–1232. https://doi.org/10.1214/aos/1013203451 — Cited in: vignette.
- Friedman, J. H. (2002). Stochastic gradient boosting. *Computational Statistics & Data Analysis*, 38(4), 367–378.
  https://doi.org/10.1016/S0167-9473(01)00065-2 — Cited in: vignette.
- Fumero, J., Papadimitriou, M., Zakkak, F. S., Xekalaki, M., Clarkson, J. & Kotselidis, C. (2019). Dynamic application
  reconfiguration on heterogeneous hardware. In *Proceedings of the 15th ACM SIGPLAN/SIGOPS International Conference on
  Virtual Execution Environments (VEE 2019)*, 165–178. https://doi.org/10.1145/3313808.3313819 (the paper TornadoVM asks
  to cite) — Cited in: vignette.
- Gelman, A., Carlin, J. B., Stern, H. S. & Rubin, D. B. (2004). *Bayesian Data Analysis* (2nd ed.). Chapman &
  Hall/CRC. https://doi.org/10.1201/9780429258480 (Crossref dates the edition 2003; the book carries a 2004
  copyright) — Cited in: vignette.
- Geman, S. & Geman, D. (1984). Stochastic relaxation, Gibbs distributions, and the Bayesian restoration of images.
  *IEEE Transactions on Pattern Analysis and Machine Intelligence*, PAMI-6(6), 721–741.
  https://doi.org/10.1109/TPAMI.1984.4767596 — Cited in: vignette.
- George, E., Laud, P., Logan, B., McCulloch, R. & Sparapani, R. (2019). Fully nonparametric Bayesian additive
  regression trees. In *Topics in Identification, Limited Dependent Variables, Partial Observability,
  Experimentation, and Flexible Modeling: Part B* (Advances in Econometrics, Vol. 40B), pp. 89–110. Emerald.
  https://doi.org/10.1108/S0731-90532019000040B006 — Cited in: roadmap.
- Hahn, P. R., Murray, J. S. & Carvalho, C. M. (2020). Bayesian regression tree models for causal inference:
  regularization, confounding, and heterogeneous effects (with discussion). *Bayesian Analysis*, 15(3), 965–1056.
  https://doi.org/10.1214/19-BA1195 — Cited in: roadmap, vignette.
- Hastie, T. & Tibshirani, R. (2000). Bayesian backfitting (with comments and a rejoinder by the authors).
  *Statistical Science*, 15(3), 196–223. https://doi.org/10.1214/ss/1009212815 — Cited in: vignette.
- Hastings, W. K. (1970). Monte Carlo sampling methods using Markov chains and their applications. *Biometrika*,
  57(1), 97–109. https://doi.org/10.2307/2334940 — Cited in: vignette.
- He, J. & Hahn, P. R. (2023). Stochastic tree ensembles for regularized nonlinear regression. *Journal of the
  American Statistical Association*, 118(541), 551–570. https://doi.org/10.1080/01621459.2021.1942012
  — Cited in: roadmap, vignette, Rd, NEWS.
- He, J., Yalov, S. & Hahn, P. R. (2019). XBART: accelerated Bayesian additive regression trees. In *Proceedings of
  the 22nd International Conference on Artificial Intelligence and Statistics (AISTATS 2019)*, PMLR 89, 1130–1138.
  https://proceedings.mlr.press/v89/he19a.html (no DOI; preprint arXiv:1810.02215) — Cited in: roadmap,
  vignette.
- Hill, J. L. (2011). Bayesian nonparametric modeling for causal inference. *Journal of Computational and Graphical
  Statistics*, 20(1), 217–240. https://doi.org/10.1198/jcgs.2010.08162 — Cited in: roadmap, vignette.
- Jamieson, K. & Talwalkar, A. (2016). Non-stochastic best arm identification and hyperparameter optimization. In
  *Proceedings of the 19th International Conference on Artificial Intelligence and Statistics (AISTATS 2016)*, PMLR 51, 240–248.
  https://proceedings.mlr.press/v51/jamieson16.html (no DOI) — Cited in: vignette, Rd.
- Jeong, S. & Ročková, V. (2023). The art of BART: minimax optimality over nonhomogeneous smoothness in high
  dimension. *Journal of Machine Learning Research*, 24(337), 1–65. https://jmlr.org/papers/v24/22-0382.html
  (no DOI; preprint arXiv:2008.06620) — Cited in: roadmap.
- Jones, D. R., Schonlau, M. & Welch, W. J. (1998). Efficient global optimization of expensive black-box functions.
  *Journal of Global Optimization*, 13(4), 455–492. https://doi.org/10.1023/A:1008306431147 — Cited in: vignette, Rd.
- Kapelner, A. & Bleich, J. (2015). Prediction with missing data via Bayesian additive regression trees. *Canadian
  Journal of Statistics*, 43(2), 224–239. https://doi.org/10.1002/cjs.11248 (preprint arXiv:1306.0618) — Cited in:
  roadmap, vignette, Rd (some places as "Kapelner and Bleich (2013)").
- Kapelner, A. & Bleich, J. (2016). bartMachine: machine learning with Bayesian additive regression trees. *Journal
  of Statistical Software*, 70(4), 1–40. https://doi.org/10.18637/jss.v070.i04 (preprint arXiv:1312.2171, first
  titled "bartMachine: a powerful tool for machine learning") — Cited in: CITATION, README, roadmap, vignette, Rd,
  Java source comments.
- Kibler, D., Aha, D. W. & Albert, M. K. (1989). Instance-based prediction of real-valued attributes. *Computational
  Intelligence*, 5(2), 51–57. https://doi.org/10.1111/j.1467-8640.1989.tb00315.x — Cited in: vignette.
- Kindo, B. P., Wang, H., Hanson, T. & Peña, E. A. (2016). Bayesian quantile additive regression trees.
  arXiv:1607.02676. https://doi.org/10.48550/arXiv.1607.02676 — Cited in: roadmap.
- Kindo, B. P., Wang, H. & Peña, E. A. (2016). Multinomial probit Bayesian additive regression trees. *Stat*, 5(1),
  119–131. https://doi.org/10.1002/sta4.110 (preprint arXiv:1309.7821, first titled "MBACT – multiclass Bayesian
  additive classification trees") — Cited in: roadmap, vignette.
- Krantsevich, N., He, J. & Hahn, P. R. (2023). Stochastic tree ensembles for estimating heterogeneous effects. In
  *Proceedings of the 26th International Conference on Artificial Intelligence and Statistics (AISTATS 2023)*,
  PMLR 206, 6120–6131. https://proceedings.mlr.press/v206/krantsevich23a.html (no DOI) — Cited in: roadmap.
- Lakshminarayanan, B., Roy, D. M. & Teh, Y. W. (2015). Particle Gibbs for Bayesian additive regression trees. In
  *Proceedings of the 18th International Conference on Artificial Intelligence and Statistics (AISTATS 2015)*,
  PMLR 38, 553–561. https://proceedings.mlr.press/v38/lakshminarayanan15.html (no DOI) — Cited in: roadmap, vignette.
- Li, Y., Linero, A. R. & Murray, J. S. (2023). Adaptive conditional distribution estimation with Bayesian decision
  tree ensembles. *Journal of the American Statistical Association*, 118(543), 2129–2142.
  https://doi.org/10.1080/01621459.2022.2037431 — Cited in: roadmap.
- Liaw, A. & Wiener, M. (2002). Classification and regression by randomForest. *R News*, 2(3), 18–22.
  https://journal.r-project.org/articles/RN-2002-022/ (no DOI) — Cited in: vignette.
- Linero, A. R. (2018). Bayesian regression trees for high-dimensional prediction and variable selection. *Journal
  of the American Statistical Association*, 113(522), 626–636. https://doi.org/10.1080/01621459.2016.1264957
  — Cited in: roadmap, vignette, Rd, NEWS.
- Linero, A. R. (2025). Generalized Bayesian additive regression trees models: beyond conditional conjugacy.
  *Journal of the American Statistical Association*, 120(549), 356–369.
  https://doi.org/10.1080/01621459.2024.2337156 (online 2024) — Cited in: roadmap.
- Linero, A. R., Bose, S. & Murray, J. S. (2026). Bayesian additive distribution regression. arXiv:2603.06462.
  https://doi.org/10.48550/arXiv.2603.06462 — Cited in: roadmap (as DistBART).
- Linero, A. R., Sinha, D. & Lipsitz, S. R. (2020). Semiparametric mixed-scale models using shared Bayesian forests.
  *Biometrics*, 76(1), 131–144. https://doi.org/10.1111/biom.13107 — Cited in: roadmap, vignette.
- Linero, A. R. & Yang, Y. (2018). Bayesian regression tree ensembles that adapt to smoothness and sparsity.
  *Journal of the Royal Statistical Society, Series B*, 80(5), 1087–1110. https://doi.org/10.1111/rssb.12293
  — Cited in: roadmap, vignette.
- Liu, Y., Ročková, V. & Wang, Y. (2021). Variable selection with ABC Bayesian forests. *Journal of the Royal
  Statistical Society, Series B*, 83(3), 453–481. https://doi.org/10.1111/rssb.12423 — Cited in: roadmap.
- Maia, M., Murphy, K. & Parnell, A. C. (2024). GP-BART: a novel Bayesian additive regression trees approach using
  Gaussian processes. *Computational Statistics & Data Analysis*, 190, 107858.
  https://doi.org/10.1016/j.csda.2023.107858 — Cited in: roadmap.
- Marsaglia, G. & Tsang, W. W. (2000). A simple method for generating gamma variables. *ACM Transactions on
  Mathematical Software*, 26(3), 363–372. https://doi.org/10.1145/358407.358414 — Cited in: roadmap, NEWS.
- Murray, J. S. (2021). Log-linear Bayesian additive regression trees for multinomial logistic and count regression
  models. *Journal of the American Statistical Association*, 116(534), 756–769.
  https://doi.org/10.1080/01621459.2020.1813587 — Cited in: roadmap, vignette.
- Nguyen, P.-H. V., Yee, R. & Deshpande, S. K. (2025). Oblique Bayesian additive regression trees. *Transactions on
  Machine Learning Research*. https://openreview.net/forum?id=l4Qnj4tHBx (no DOI; preprint arXiv:2411.08849,
  https://doi.org/10.48550/arXiv.2411.08849) — Cited in: roadmap.
- Olson, R. S., La Cava, W., Orzechowski, P., Urbanowicz, R. J. & Moore, J. H. (2017). PMLB: a large benchmark suite
  for machine learning evaluation and comparison. *BioData Mining*, 10, 36.
  https://doi.org/10.1186/s13040-017-0154-4 — Cited in: vignette.
- Orlandi, V., Murray, J. S., Linero, A. R. & Volfovsky, A. (2021). Density regression with Bayesian additive
  regression trees. arXiv:2112.12259. https://doi.org/10.48550/arXiv.2112.12259 — Cited in: roadmap.
- Park, S., Kong, I. & Kim, Y. (2025). Bayesian additive regression trees for functional ANOVA model.
  arXiv:2509.03317. https://doi.org/10.48550/arXiv.2509.03317 — Cited in: roadmap.
- Petrillo, G. (2024). Very fast Bayesian additive regression trees on GPU. arXiv:2410.23244.
  https://doi.org/10.48550/arXiv.2410.23244 — Cited in: roadmap, vignette.
- Phipson, B. & Smyth, G. K. (2010). Permutation p-values should never be zero: calculating exact p-values when
  permutations are randomly drawn. *Statistical Applications in Genetics and Molecular Biology*, 9(1), Article 39.
  https://doi.org/10.2202/1544-6115.1585 — Cited in: vignette, Rd.
- Prado, E. B., Moral, R. A. & Parnell, A. C. (2021). Bayesian additive regression trees with model trees.
  *Statistics and Computing*, 31(3), 20. https://doi.org/10.1007/s11222-021-09997-3 — Cited in: roadmap.
- Pratola, M. T. (2016). Efficient Metropolis–Hastings proposal mechanisms for Bayesian regression tree models.
  *Bayesian Analysis*, 11(3), 885–911. https://doi.org/10.1214/16-BA999 — Cited in: roadmap, vignette.
- Pratola, M. T., Chipman, H. A., Gattiker, J. R., Higdon, D. M., McCulloch, R. & Rust, W. N. (2014). Parallel
  Bayesian additive regression trees. *Journal of Computational and Graphical Statistics*, 23(3), 830–852.
  https://doi.org/10.1080/10618600.2013.841584 — Cited in: vignette (as a 2013 University of Chicago technical
  report by Pratola, Chipman, Higdon, McCulloch & Rust).
- Pratola, M. T., Chipman, H. A., George, E. I. & McCulloch, R. E. (2020). Heteroscedastic BART via multiplicative
  regression trees. *Journal of Computational and Graphical Statistics*, 29(2), 405–417.
  https://doi.org/10.1080/10618600.2019.1677243 — Cited in: roadmap, vignette.
- Robert, C. P. (1995). Simulation of truncated normal variables. *Statistics and Computing*, 5(2), 121–125.
  https://doi.org/10.1007/BF00143942 — Cited in: the engine (`bart_rng.cpp`).
- Ročková, V. & Saha, E. (2019). On theory for BART. In *Proceedings of the 22nd International Conference on
  Artificial Intelligence and Statistics (AISTATS 2019)*, PMLR 89, 2839–2848.
  https://proceedings.mlr.press/v89/rockova19a.html (no DOI) — Cited in: roadmap.
- Ročková, V. & van der Pas, S. (2020). Posterior concentration for Bayesian regression trees and forests. *Annals
  of Statistics*, 48(4), 2108–2131. https://doi.org/10.1214/19-AOS1879 — Cited in: roadmap.
- Ronen, O., Saarinen, T., Tan, Y. S., Duncan, J. & Yu, B. (2022). A mixing time lower bound for a simplified
  version of BART. arXiv:2210.09352. https://doi.org/10.48550/arXiv.2210.09352 — Cited in: roadmap.
- Saha, E. (2023). Generalized Bayesian additive regression trees: theory and software. arXiv:2304.12505.
  https://doi.org/10.48550/arXiv.2304.12505 (v1 was titled "Theory of posterior concentration for generalized
  Bayesian additive regression trees") — Cited in: roadmap.
- Schreiber, R. & Van Loan, C. (1989). A storage-efficient WY representation for products of Householder transformations.
  *SIAM Journal on Scientific and Statistical Computing*, 10(1), 53–57. https://doi.org/10.1137/0910005 — Cited in: the engine
  (`bart_least_squares.h`).
- Solano, P., Van Horn, M. L., Walters, K., Besendorfer, P., Kuhlemeier, A., Martínez-Ramón, M. & Jaki, T. (2025).
  A Bayesian additive regression trees model for zero and one inflated data for predicting individual treatment
  effects in alcohol use disorder trials. arXiv:2507.19848. https://doi.org/10.48550/arXiv.2507.19848 — Cited in:
  roadmap (as HOBZ-BART).
- Sparapani, R. A., Logan, B. R., McCulloch, R. E. & Laud, P. W. (2016). Nonparametric survival analysis using
  Bayesian additive regression trees (BART). *Statistics in Medicine*, 35(16), 2741–2753.
  https://doi.org/10.1002/sim.6893 — Cited in: roadmap, vignette.
- Sparapani, R. A., Logan, B. R., McCulloch, R. E. & Laud, P. W. (2020). Nonparametric competing risks analysis
  using Bayesian additive regression trees. *Statistical Methods in Medical Research*, 29(1), 57–77.
  https://doi.org/10.1177/0962280218822140 — Cited in: roadmap, vignette.
- Sparapani, R. A., Rein, L. E., Tarima, S. S., Jackson, T. A. & Meurer, J. R. (2020). Non-parametric recurrent
  events analysis with BART and an application to the hospital admissions of patients with diabetes.
  *Biostatistics*, 21(1), 69–85. https://doi.org/10.1093/biostatistics/kxy032 — Cited in: roadmap, vignette.
- Starling, J. E., Murray, J. S., Carvalho, C. M., Bukowski, R. K. & Scott, J. G. (2020). BART with targeted
  smoothing: an analysis of patient-specific stillbirth risk. *Annals of Applied Statistics*, 14(1), 28–50.
  https://doi.org/10.1214/19-AOAS1268 — Cited in: roadmap.
- Taddy, M. A., Gramacy, R. B. & Polson, N. G. (2011). Dynamic trees for learning and design. *Journal of the
  American Statistical Association*, 106(493), 109–123. https://doi.org/10.1198/jasa.2011.ap09769 — Cited in:
  vignette.
- Tan, Y. S., Ronen, O., Saarinen, T. & Yu, B. (2024). On the computational efficiency of Bayesian additive
  regression trees: an asymptotic analysis. arXiv:2406.19958. https://doi.org/10.48550/arXiv.2406.19958 (v1 was
  titled "The computational curse of big data for Bayesian additive regression trees: a hitting time analysis")
  — Cited in: roadmap.
- Tian, J., Chipman, H. & Loughin, T. (2026). MLCBART: multilabel classification with Bayesian additive regression
  trees. arXiv:2601.08964. https://doi.org/10.48550/arXiv.2601.08964 — Cited in: roadmap.
- Twala, B. E. T. H., Jones, M. C. & Hand, D. J. (2008). Good methods for coping with missing data in decision
  trees. *Pattern Recognition Letters*, 29(7), 950–956. https://doi.org/10.1016/j.patrec.2008.01.010 — Cited in:
  vignette.
- Um, S., Linero, A. R., Sinha, D. & Bandyopadhyay, D. (2023). Bayesian additive regression trees for multivariate
  skewed responses. *Statistics in Medicine*, 42(3), 246–263. https://doi.org/10.1002/sim.9613 — Cited in: roadmap.
- Vehtari, A., Gelman, A., Simpson, D., Carpenter, B. & Bürkner, P.-C. (2021). Rank-normalization, folding, and
  localization: an improved R-hat for assessing convergence of MCMC (with discussion). *Bayesian Analysis*, 16(2),
  667–718. https://doi.org/10.1214/20-BA1221 — Cited in: roadmap.
- Wenkel, J. M., Smith, M. S. & Klein, N. (2026). Bayesian additive regression tree copula processes for scalable
  distributional prediction. arXiv:2601.04913. https://doi.org/10.48550/arXiv.2601.04913 — Cited in: roadmap.
- Wright, M. N. & Ziegler, A. (2017). ranger: a fast implementation of random forests for high dimensional data in C++
  and R. *Journal of Statistical Software*, 77(1), 1–17. https://doi.org/10.18637/jss.v077.i01 — Cited in: vignette.
- Xu, Y., Hogan, J., Daniels, M., Kantor, R. & Mwangi, A. (2025). Augmentation samplers for multinomial probit
  Bayesian additive regression trees. *Journal of Computational and Graphical Statistics*, 34(2), 498–508.
  https://doi.org/10.1080/10618600.2024.2388605 (online 2024) — Cited in: roadmap.
- Yee, R., Ghosh, S. & Deshpande, S. K. (2024). Scalable piecewise smoothing with BART. arXiv:2411.07984.
  https://doi.org/10.48550/arXiv.2411.07984 — Cited in: roadmap (as ridgeBART).
- Zhou, Q. & Liu, J. S. (2008). Extracting sequence features to predict protein–DNA interactions: a comparative
  study. *Nucleic Acids Research*, 36(12), 4137–4148. https://doi.org/10.1093/nar/gkn361 — Cited in: vignette.

## Software and data

- Bache, K. & Lichman, M. (2013). UCI Machine Learning Repository. University of California, Irvine.
  https://archive.ics.uci.edu/ (no DOI) — Cited in: vignette, Rd (`automobile` data source).
- Chipman, H. & McCulloch, R. *BayesTree: Bayesian additive regression trees*. R package (CRAN).
  https://doi.org/10.32614/CRAN.package.BayesTree — Cited in: vignette (version 0.3-1.3, 2016).
- Dorie, V., Chipman, H. & McCulloch, R. *dbarts: discrete Bayesian additive regression trees sampler*. R package
  (CRAN). https://doi.org/10.32614/CRAN.package.dbarts — Cited in: vignette (version 0.8-5, 2014, which listed the
  authors as Chipman, McCulloch & Dorie).
- R Core Team. *R: A Language and Environment for Statistical Computing*. R Foundation for Statistical Computing,
  Vienna, Austria. https://www.R-project.org/ (no DOI) — Cited in: vignette (2016 release).
- Schlimmer, J. (1985). Automobile [dataset]. UCI Machine Learning Repository. https://doi.org/10.24432/C5B01C
  — The `automobile` data set shipped with the package (Rd); the vignette credits it to Kibler, Aha & Albert (1989)
  and the UCI repository.
- Urbanek, S. *rJava: low-level R to Java interface*. R package (CRAN). https://doi.org/10.32614/CRAN.package.rJava
  — Cited in: vignette (version 1.0-18, 2026).
