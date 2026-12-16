# Split-probability priors in the BART theory papers (read from the arXiv PDFs during this study)

* Chipman, George & McCulloch (1998, 2010), used by bartMachine: p_split(d) = alpha (1 + d)^-beta, defaults
  alpha = 0.95, beta = 2 (d = node depth, root d = 0).
* Rockova & Saha (2019, AISTATS, "On theory for BART", arXiv 1810.00787), Sec. 5, eq. (19): with their proof
  technique the CGM prior's polynomial decay is "not enough" to give the tail bound Pi(K > k) <~ exp(-C k log k) on the
  number of leaves; they propose p_split(Omega) proportional to alpha^d(Omega) for some 0 < alpha < 1/2.
  Lemma 6.1 / Theorem 7.1 state it as p_split = alpha^d with 1/n <= alpha < 1/2, T (number of trees) fixed, nu-Hoelder
  f0 with 0 < nu <= 1, p <~ log^{1/2} n, regular fixed design; result: near-minimax posterior concentration
  eps_n = n^{-nu/(2nu+p)} log^{1/2} n. Literal alpha^d gives p_split(root) = 1 (no stumps under the prior).
  No practical value is recommended.
* Rockova & van der Pas (2020, Ann. Statist. 48(4), arXiv 1708.08734): their theorems use a conditionally uniform
  tree prior given the number of leaves K with a complexity prior on K, plus a spike-and-slab prior on the active set
  (not the Galton-Watson prior). Remark 4.3: the CGM prior is covered if the split probability is modified to
  pi(d) proportional to a^d for some 1/n < a <= 1/2, citing Rockova & Saha.
* Jeong & Rockova (2023, JMLR 24, "The art of BART", arXiv 2008.06620), Sec. 3.1: a node at depth l splits with
  probability nu^(l+1), nu in (0, 1/2), T fixed. Their simulations (Table 1) compare alpha(l+1)^-beta with alpha = 0.3,
  beta = 2 against nu^(l+1) with nu = 0.3, "to make the two priors roughly similar for small l", and report "the two
  priors exhibit similar empirical behavior".
* Linero & Yang (2018, JRSS-B 80(5), arXiv 1707.09461, soft BART): keep the CGM form q(k) = gamma (1 + k)^-beta; they
  instead put a prior on the number of trees T (e.g. geometric) and truncate tree depth (Pi(D_t > d0) = 0). They do
  not use a faster-decaying split probability (Jeong & Rockova: Linero & Yang "handled this issue by assigning a prior
  on the number T of trees"). The roadmap's grouping of Linero & Yang with the exponential-decay papers is inaccurate.

Mapping to bartMachine's tree_prior = "exponential": p_split(d) = alpha * depth_decay^d.
  Rockova & Saha alpha^d   -> alpha = 1, depth_decay = alpha_RS (alpha = 1 makes stumps impossible; not studied).
  Jeong & Rockova nu^(d+1) -> alpha = depth_decay = nu.
All concern a fixed number of trees and the Galton-Watson tree prior, as in bartMachine; the grow/prune/change sampler
is not part of the theory (it targets whichever prior is chosen).
