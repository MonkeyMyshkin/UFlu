// SPDX-License-Identifier: GPL-3.0-or-later
//
// Two-group SEIR model with Erlang (gamma, integer shape) latent and infectious
// periods, as a discrete-time multinomial (binomial-chain) tau-leap.
//
// State layout (doubles holding whole numbers in stochastic mode), group-major:
//   group g = 0 (low risk), 1 (high risk), each block of length kE + kI + 3:
//   [ S, E1..E_kE, I1..I_kI, R, D ]
//
// Each day is split into `substeps` steps of length dt = 1/substeps. In each
// step every draw uses the state at the start of the step, then all moves are
// applied together, so the population is conserved exactly.
//
//   Infection:   S_g -> E1_g  with prob 1 - exp(-lambda_g dt),
//                lambda_g = mult_sus_g * sum_h beta[g,h] * I_h / N_alive
//   Progression: each E or I stage moves on with prob p = k dt / mu
//                (mean-matched: the number of steps spent in a stage is
//                geometric with mean mu/(k dt), so the mean duration is
//                exactly mu/k per stage and mu overall)
//   Outcome:     exits from the last I stage die with prob
//                min(1, ifr_g * mort_mult_g), otherwise recover.
//
// With stochastic = false every draw is replaced by its expectation, giving
// the deterministic large-population limit of the same discrete model.

#include <Rcpp.h>
#include <algorithm>
#include <cmath>
using namespace Rcpp;

namespace {

inline double draw(double n, double p, bool stochastic) {
  if (n <= 0.0 || p <= 0.0) return 0.0;
  if (p >= 1.0) return n;
  return stochastic ? R::rbinom(n, p) : n * p;
}

}  // namespace

// [[Rcpp::export(.seir2_cpp)]]
List seir2_cpp(NumericVector state, NumericMatrix beta,
               int kE, int kI, double muE, double muI,
               NumericVector ifr, NumericVector mult_sus, NumericVector mort_mult,
               int days, int substeps, bool stochastic) {
  const int G = 2;
  const int block = kE + kI + 3;
  if (kE < 1 || kI < 1) stop("Erlang shapes kE and kI must be >= 1");
  if (state.size() != G * block) stop("state has length %d, expected %d", state.size(), G * block);
  if (beta.nrow() != G || beta.ncol() != G) stop("beta must be a 2 x 2 matrix");
  if (ifr.size() != G || mult_sus.size() != G || mort_mult.size() != G)
    stop("ifr, mult_sus and mort_mult must have length 2");
  if (days < 0 || substeps < 1) stop("days must be >= 0 and substeps >= 1");

  const double dt = 1.0 / substeps;
  const double pE = kE * dt / muE;
  const double pI = kI * dt / muI;
  if (pE > 1.0 || pI > 1.0)
    stop("time step too coarse: need substeps >= max(kE/muE, kI/muI) (pE = %.3f, pI = %.3f)", pE, pI);

  // Offsets within a group block
  const int oS = 0, oE = 1, oI = 1 + kE, oR = 1 + kE + kI, oD = 2 + kE + kI;

  std::vector<double> x(state.begin(), state.end());
  std::vector<double> mE(kE), mI(kI);

  // Daily output columns
  const int NC = 13;
  NumericMatrix daily(days, NC);
  colnames(daily) = CharacterVector::create(
      "day", "inf_low", "inf_high", "onset_low", "onset_high",
      "exit_low", "exit_high", "death_low", "death_high",
      "E_low", "E_high", "I_low", "I_high");

  for (int d = 0; d < days; ++d) {
    double inf[G] = {0, 0}, onset[G] = {0, 0}, exits[G] = {0, 0}, deaths[G] = {0, 0};

    for (int s = 0; s < substeps; ++s) {
      // Totals at the start of the step
      double Itot[G], Nalive = 0.0;
      for (int g = 0; g < G; ++g) {
        const int b = g * block;
        Itot[g] = 0.0;
        for (int j = 0; j < kI; ++j) Itot[g] += x[b + oI + j];
        for (int j = 0; j < oD; ++j) Nalive += x[b + j];
      }

      for (int g = 0; g < G; ++g) {
        const int b = g * block;

        double lambda = 0.0;
        if (Nalive > 0.0) {
          for (int h = 0; h < G; ++h) lambda += beta(g, h) * Itot[h];
          lambda *= mult_sus[g] / Nalive;
        }
        const double pInf = 1.0 - std::exp(-lambda * dt);

        // All draws from start-of-step values
        const double newInf = draw(x[b + oS], pInf, stochastic);
        for (int j = 0; j < kE; ++j) mE[j] = draw(x[b + oE + j], pE, stochastic);
        for (int j = 0; j < kI; ++j) mI[j] = draw(x[b + oI + j], pI, stochastic);
        const double out = mI[kI - 1];
        const double pDie = std::min(1.0, std::max(0.0, ifr[g] * mort_mult[g]));
        const double die = draw(out, pDie, stochastic);

        // Apply moves
        x[b + oS] -= newInf;
        x[b + oE] += newInf;
        for (int j = 0; j < kE; ++j) {
          x[b + oE + j] -= mE[j];
          if (j + 1 < kE) x[b + oE + j + 1] += mE[j]; else x[b + oI] += mE[j];
        }
        for (int j = 0; j < kI; ++j) {
          x[b + oI + j] -= mI[j];
          if (j + 1 < kI) x[b + oI + j + 1] += mI[j];
        }
        x[b + oR] += out - die;
        x[b + oD] += die;

        inf[g] += newInf;
        onset[g] += mE[kE - 1];
        exits[g] += out;
        deaths[g] += die;
      }
    }

    daily(d, 0) = d + 1;
    for (int g = 0; g < G; ++g) {
      const int b = g * block;
      double E = 0.0, I = 0.0;
      for (int j = 0; j < kE; ++j) E += x[b + oE + j];
      for (int j = 0; j < kI; ++j) I += x[b + oI + j];
      daily(d, 1 + g) = inf[g];
      daily(d, 3 + g) = onset[g];
      daily(d, 5 + g) = exits[g];
      daily(d, 7 + g) = deaths[g];
      daily(d, 9 + g) = E;
      daily(d, 11 + g) = I;
    }
  }

  NumericVector new_state(x.begin(), x.end());
  new_state.attr("names") = state.attr("names");
  return List::create(_["state"] = new_state, _["daily"] = daily);
}
