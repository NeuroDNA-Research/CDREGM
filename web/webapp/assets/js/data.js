// Published model coefficients used in the teaching exercises.
// Standardization bounds used in Applied Exercise 2 (§12)
const G_MAX = 83066; // Singapore
const G_MIN = 1112;

// OLS Stage-1 model (§6): ĝ = C·C + D·D + R·R + CDR·(C·D·R) + N·N ,  R²adj = 83%, n = 79
const OLS = { C: 1.53, D: 0.14, R: 0.23, CDR: -1.21, N: 0.38, R2: 0.83 };

// First-stage 2SLS (§6): Ĉ = const + L·L + D·D + R·R + CDR·(C·D·R) − N·N ,  R²adj = 95%
const STAGE1 = { const: 0.04, L: -0.07, D: -0.16, R: 0.22, CDR: 1.11, N: -0.02, R2: 0.95 };

// Second-stage 2SLS (§6): ĝ = Ĉ·chat + D·D + R·R + CDR·(Ĉ·D·R) + N·N ,  R²adj = 74%
const STAGE2 = { ehat: 1.30, D: 0.12, R: 0.28, CDR: -0.98, N: 0.39, R2: 0.74 };

// Parametric-derivation coefficients (§9), P1 §4.1–4.3
const GROWTH_PARAMS = {
  beta0: -0.00051,
  betaC: 1.534346,
  betaEhat: 1.295617,
  betaD: 0.116963,
  betaR: 0.275395354,
  betaCDR: -0.98133,
  betaN: 0.388146,
  ehatRef: 0.85
};

function clamp01(x) { return Math.max(0, Math.min(1, x)); }

function olsGHat({ C, D, R, N }) {
  return OLS.C * C + OLS.D * D + OLS.R * R + OLS.CDR * (C * D * R) + OLS.N * N;
}

function stage2GHat({ ehat, D, R, N }) {
  return STAGE2.ehat * ehat + STAGE2.D * D + STAGE2.R * R + STAGE2.CDR * (ehat * D * R) + STAGE2.N * N;
}

// Inverse of g = (G - Gmin)/(Gmax - Gmin)  ->  G = g*(Gmax-Gmin) + Gmin
function inverseGDP(g, gmax = G_MAX, gmin = G_MIN) {
  return g * (gmax - gmin) + gmin;
}

// Expected endogenous growth (§9, P1 §4.1) — constant, does not vary with Ĉ
function expectedGrowth(p = GROWTH_PARAMS) {
  return 0.5 * (p.beta0 + (p.betaC - p.betaEhat) + p.betaD + p.betaR + p.betaCDR + p.betaN);
}

// Theoretical maximum endogenous growth as a function of Ĉ (§9, P1 §4.3)
function maxGrowth(ehat, p = GROWTH_PARAMS) {
  return p.beta0
    + (p.betaC - p.betaEhat) / 2
    + p.betaD / 2
    + p.betaR / 2
    + (p.betaCDR * ehat) / 4
    + p.betaN / 2;
}

function fmtPct(x, digits = 1) { return (x * 100).toFixed(digits) + "%"; }
function fmtUSD(x) { return "$" + Math.round(x).toLocaleString("en-US"); }
