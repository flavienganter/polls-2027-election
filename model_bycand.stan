data {

  // Poll data
  int N;
  int id_cand;
  array[N] int tot_eff;
  vector<lower=0,upper=1>[N] lo;     // Lower bound of the rounding interval
  vector<lower=0,upper=1>[N] hi;     // Upper bound of the rounding interval
  array[N] int<lower=0,upper=2> lik_type; // 0: density x width (fine rounding),
                                          // 1: exact interval probability,
                                          // 2: truncated value (lower bound = 0)
  array[N] int id_poll;
  int P;
  array[N] int id_date;
  array[N] int id_house;
  int F;
  matrix[N,2] U;      // Population definition (unsure_1, unsure_2)
  int<lower=0> K;     // Number of scenario dummies for this candidate
  matrix[N,K] X;      // Scenario dummies (centered)
  vector[K] x_ref;    // Reference scenario (centered)
  int<lower=0> K_t;   // Number of dummies with a time-varying effect
  matrix[N,K_t] XT;   // Those dummies (centered) x time (months before the last day)

  // Random walk
  int<lower=2> W;     // Number of weekly nodes
  int D;              // Number of days
  matrix[W,D] S;      // Linear interpolation weights (days between two weekly nodes)
  matrix[D,K_t] XT_ref; // Time-varying dummies x time for the reference scenario, by day
  real<lower=0> sigma_scale; // Prior scale of the weekly innovations (logit scale)

}
transformed data {
  // Gauss-Legendre quadrature (5 points) over each rounding interval
  vector[N] mid   = (lo + hi) / 2;
  vector[N] log_w = log(hi - lo);
  vector[5] gl_t = [-0.9061798459386640, -0.5384693101056831, 0, 0.5384693101056831, 0.9061798459386640]';
  vector[5] gl_w = [0.2369268850561891, 0.4786286704993665, 0.5688888888888889, 0.4786286704993665, 0.2369268850561891]';
  array[N] vector[5] q_x;      // quadrature nodes
  array[N] vector[5] q_logw;   // log quadrature weights
  for (i in 1:N) {
    real half = (hi[i] - lo[i]) / 2;
    q_x[i]    = mid[i] + half * gl_t;
    q_logw[i] = log(half * gl_w);
  }
}
parameters {

  // Random walk (non-centered)
  real alpha_1;              // Level at the first weekly node
  vector[W-1] z;             // Standardized weekly innovations
  real<lower=0> sigma;       // Weekly volatility (logit scale)

  // Covariates
  array[P] real mu;
  array[F] real lambda;
  array[2] real beta;
  array[2] real nu;
  vector[K] gamma;           // Scenario effects (on the last day if time-varying)
  vector[K_t] delta;         // Change of the time-varying effects per 30 days
  real<lower=0> tau_mu;
  real<lower=0> tau_lambda;

}
transformed parameters {

  vector[W] alpha;
  row_vector[D] trend;
  vector<lower=0,upper=1>[N] theta;

  // Latent voting intention: random walk over weekly nodes,
  // linearly interpolated between nodes
  alpha[1] = alpha_1;
  for (w in 2:W)
    alpha[w] = alpha[w-1] + sigma * z[w-1];
  trend = alpha' * S;

  for (i in 1:N)
    theta[i] = inv_logit(trend[id_date[i]] + // Latent trend
                         tau_mu * mu[id_poll[i]] + // Poll effect
                         tau_lambda * lambda[id_house[i]] + // House effect
                         U[i,1] * (beta[1] + nu[1] * (id_date[i] - 1)) + // Population definition
                         U[i,2] * (beta[2] + nu[2] * (id_date[i] - 1)) +
                         X[i] * gamma + XT[i] * delta); // Scenario

}
model {

  // Priors

    // Random walk
    alpha_1 ~ normal(-2, 2);             // Logit scale: centred on ~12%
    z ~ std_normal();
    sigma ~ normal(0, sigma_scale);      // Half-normal

    // Poll effect
    mu ~ normal(0, 1);
    tau_mu ~ student_t(3, 0, 1);

    // House effect
    lambda ~ normal(0, 1);
    tau_lambda ~ student_t(3, 0, 1);

    // Population definition effects
    beta ~ normal(0, 1);
    nu ~ normal(0, 1);

    // Scenario effects
    gamma ~ normal(0, 1);
    delta ~ normal(0, 0.5);


  // Likelihood: the published value is the rounded version of a latent share
  // v ~ Beta(theta N, (1 - theta) N); its probability is that of the rounding
  // interval [lo, hi] (rounding errors integrated out). The integral of the
  // Beta density over the interval is computed by 5-point Gauss-Legendre
  // quadrature (fine rounding, 0.1 point or less: midpoint rule)
  for (i in 1:N) {
    real a = theta[i] * tot_eff[i];
    real b = (1 - theta[i]) * tot_eff[i];
    if (lik_type[i] == 0) {
      target += beta_lpdf(mid[i] | a, b) + log_w[i];
    } else {
      vector[5] lq;
      for (k in 1:5)
        lq[k] = beta_lpdf(q_x[i][k] | a, b) + q_logw[i][k];
      target += log_sum_exp(lq);
    }
  }

}
generated quantities {

  // Estimate each candidate's score in the reference scenario for every
  // day between the candidate's first poll and the date of the most recent poll
  array[D] real<lower=0,upper=1> prob;
  real scen_ref = dot_product(x_ref, gamma);
  for (d in 1:D)
      prob[d] = inv_logit(trend[d] + scen_ref + XT_ref[d] * delta);

}
