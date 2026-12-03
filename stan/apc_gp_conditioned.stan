// Age-period-cohort model with three Gaussian processes CONDITIONED on having no straight-line part.
// Same model as stan/apc_gp_constrained.stan, but the constraint is imposed by conditioning the GP on
//   sum_g w_g f(x_g) = 0   and   sum_g w_g x_g f(x_g) = 0     (w_g = number of observations at x_g)
// instead of projecting the basis.
//
// HSGP:  f = Phi * beta,  beta ~ N(0, D),  D = diag(S_j)  (spectral density at the frequencies).
// The constraint is the linear condition  C beta = 0  with  C = A' W Phi  (2 x M, passed as data).
// Conditioning a Gaussian vector on C beta = 0 gives  beta | C beta = 0 ~ N(0, D - D C' (C D C')^-1 C D),
// obtained exactly by the update (Matheron / conditioning by kriging):
//        beta = beta0 - D C' (C D C')^-1 C beta0,      beta0 ~ N(0, D)  [ = sqrt(S) .* z ].
// C depends only on the x values, but D depends on the amplitude and lengthscale, so the update is done
// inside Stan at every iteration (a 2 x 2 solve per GP).
//
//   y[n] = a0 + a1*age[n] + a2*year[n] + f_age + f_yr + f_coh + u[woman[n]] + e[n]

functions {
  // variances S_j of the basis weights (squared-exponential kernel) at frequencies lam
  vector spd(real alpha, real ell, vector lam) {
    return square(alpha) * (sqrt(2 * pi()) * ell) * exp(-0.5 * square(ell) * square(lam));
  }
  // conditioned basis weights: beta = beta0 - D C' (C D C')^-1 C beta0
  vector cond_beta(vector z, vector s, matrix C) {
    vector[rows(z)] b0 = sqrt(s) .* z;
    matrix[2, rows(z)] CD = C .* rep_matrix(s', 2);              // C D   (columns scaled by S_j)
    matrix[2, 2] CDC = CD * C' + diag_matrix(rep_vector(1e-10, 2));
    return b0 - CD' * (CDC \ (C * b0));
  }
}
data {
  int<lower=1> N;
  int<lower=1> W;
  vector[N] y;
  array[N] int<lower=1, upper=W> woman;
  vector[N] age_c;
  vector[N] yr_c;
  int<lower=1> M;
  int<lower=1> G_age;  int<lower=1> G_yr;  int<lower=1> G_coh;
  matrix[G_age, M] Phi_age;                // UNprojected bases
  matrix[G_yr,  M] Phi_yr;
  matrix[G_coh, M] Phi_coh;
  matrix[2, M] C_age;  matrix[2, M] C_yr;  matrix[2, M] C_coh;   // constraints  A' W Phi
  vector<lower=0>[M] lam_age;  vector<lower=0>[M] lam_yr;  vector<lower=0>[M] lam_coh;
  vector[G_age] age_g_c;                   // distinct ages minus mean(age)   (for the net effects)
  vector[G_yr]  yr_g_c;                    // distinct years minus mean(year)
  array[N] int<lower=1, upper=G_age> idx_age;
  array[N] int<lower=1, upper=G_yr>  idx_yr;
  array[N] int<lower=1, upper=G_coh> idx_coh;
  real y_mean;
  real<lower=0> ell_med;
  real<lower=0> alpha_sd;
  real<lower=0> ell_sd;                    // prior sd of log(lengthscale) (0.3 = narrow)
  int<lower=0, upper=1> use_age;           // 1 = GP of age in the model, 0 = switched off (reduced model)
  int<lower=0, upper=1> use_yr;
  int<lower=0, upper=1> use_coh;
}
parameters {
  real a0;
  real a1;
  real a2;
  real<lower=0> alpha_age;  real<lower=0> alpha_yr;  real<lower=0> alpha_coh;
  real<lower=0> ell_age;  real<lower=0> ell_yr;  real<lower=0> ell_coh;   // fraction of the range (no upper bound)
  vector[M] z_age;  vector[M] z_yr;  vector[M] z_coh;
  vector[W] z_u;
  real<lower=0> sd_u;
  real<lower=0> sigma;
}
transformed parameters {
  vector[G_age] f_age = use_age * (Phi_age * cond_beta(z_age, spd(alpha_age, ell_age, lam_age), C_age));
  vector[G_yr]  f_yr  = use_yr * (Phi_yr  * cond_beta(z_yr,  spd(alpha_yr,  ell_yr,  lam_yr),  C_yr));
  vector[G_coh] f_coh = use_coh * (Phi_coh * cond_beta(z_coh, spd(alpha_coh, ell_coh, lam_coh), C_coh));
}
model {
  a0 ~ normal(y_mean, 5);
  a1 ~ normal(0, 0.5);
  a2 ~ normal(0, 0.5);
  alpha_age ~ normal(0, alpha_sd);  alpha_yr ~ normal(0, alpha_sd);  alpha_coh ~ normal(0, alpha_sd);
  ell_age ~ lognormal(log(ell_med), ell_sd);
  ell_yr  ~ lognormal(log(ell_med), ell_sd);
  ell_coh ~ lognormal(log(ell_med), ell_sd);
  z_age ~ std_normal();  z_yr ~ std_normal();  z_coh ~ std_normal();
  z_u ~ std_normal();
  sd_u ~ normal(0, 2);
  sigma ~ normal(0, 2);
  y ~ normal(a0 + a1 * age_c + a2 * yr_c + f_age[idx_age] + f_yr[idx_yr] + f_coh[idx_coh]
             + sd_u * z_u[woman], sigma);
}
generated quantities {
  // NET effects = straight-line trend + GP, at the distinct values of each variable
  // (the cohort has no straight-line term in the model: its net effect is the GP itself)
  vector[G_age] net_age = a1 * age_g_c + f_age;
  vector[G_yr]  net_yr  = a2 * yr_g_c  + f_yr;
  vector[G_coh] net_coh = f_coh;

  // log-likelihood of the data at this draw (summed over all answers)
  //  ll_marginal: random intercepts u integrated out (each woman's answers ~ MVN(mu, sigma^2 I + sd_u^2 J));
  //               includes the cost of a large between-woman variance
  real ll_marginal = 0;
  vector[W] ll_woman;                      // per-woman marginal log-likelihood (for LOO / WAIC afterwards)
  {
    vector[N] mu = a0 + a1 * age_c + a2 * yr_c + f_age[idx_age] + f_yr[idx_yr] + f_coh[idx_coh];
    vector[N] r = y - mu;
    vector[W] S1 = rep_vector(0, W);
    vector[W] S2 = rep_vector(0, W);
    array[W] int n_w = rep_array(0, W);
    real s2 = square(sigma);
    real su2 = square(sd_u);
    for (n in 1:N) {
      S1[woman[n]] += r[n];
      S2[woman[n]] += square(r[n]);
      n_w[woman[n]] += 1;
    }
    for (w in 1:W) {
      ll_woman[w] = -0.5 * (n_w[w] * log(2 * pi()) + (n_w[w] - 1) * log(s2) + log(s2 + n_w[w] * su2)
                            + S2[w] / s2 - su2 * square(S1[w]) / (s2 * (s2 + n_w[w] * su2)));
    }
    ll_marginal = sum(ll_woman);
  }
}
