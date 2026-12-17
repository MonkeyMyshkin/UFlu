// SPDX-License-Identifier: GPL-3.0-or-later
// Phase 0 spike: proves Rcpp -> WebAssembly -> Shinylive, and that R's RNG
// gives identical draws natively and in webR.
#include <Rcpp.h>
using namespace Rcpp;

//' Binomial depletion chain (spike)
//'
//' Starting from n individuals, each step removes Binomial(remaining, p).
//' Uses R's RNG so results respect set.seed().
//' @param n initial count
//' @param p per-step removal probability
//' @param steps number of steps
//' @return integer vector of removals per step
//' @export
// [[Rcpp::export]]
IntegerVector rbinom_chain(int n, double p, int steps) {
  IntegerVector out(steps);
  int remaining = n;
  for (int t = 0; t < steps; ++t) {
    int k = (int) R::rbinom(remaining, p);
    out[t] = k;
    remaining -= k;
  }
  return out;
}
