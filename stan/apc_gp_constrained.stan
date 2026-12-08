// Age-period-cohort model with three Gaussian processes that contain NO straight-line part.
//
//   y[n] = a0 + a1*age[n] + a2*year[n] + f_age(age[n]) + f_yr(year[n]) + f_coh(birth_year[n])
//          + u[woman[n]] + e[n],            e ~ N(0, sigma^2),  u ~ N(0, sd_u^2)
//
// Each f_k is a Hilbert-space (HSGP) approximation of a GP with squared-exponential kernel:
//   f_k(x) = sum_j  sqrt(S_k(lambda_j)) * z_kj * phi_j(x),   z_kj ~ N(0,1)
// The basis matrices PHI_* are made orthogonal to a constant and to the
// straight line in x (weighted by the number of observations at each x), so every f_k has
//   sum_n f_k(x_n) = 0   and   sum_n x_n f_k(x_n) = 0.
// The straight-line trends are carried only by a1 and a2 (= the two identified combinations
// "age slope - cohort slope" and "period slope + cohort slope").

functions {
  // HSGP, squared-exponential kernel: square root of the spectral density at the M frequencies, and the sine basis on [-L, L]
  vector diagSPD_EQ(real alpha, real rho, real L, int M) {
    return alpha * sqrt(sqrt(2 * pi()) * rho) * exp(-0.25 * square(rho * pi() / 2 / L) * square(linspaced_vector(M, 1, M)));
  }
  matrix PHI_EQ(int N, int M, real L, vector x) {
    return sin(diag_post_multiply(rep_matrix(pi() / (2 * L) * (x + L), M), linspaced_vector(M, 1, M))) / sqrt(L);
  }
  // basis made orthogonal to a constant and a straight line (weights = number of answers at each x)
  matrix project_out(matrix PHI, vector x, vector cnt) {
    matrix[rows(PHI), 2] A = append_col(rep_vector(1, rows(PHI)), x);
    return PHI - A * mdivide_left_spd(crossprod(diag_pre_multiply(sqrt(cnt), A)), A' * diag_pre_multiply(cnt, PHI));
  }
}
data {
  int<lower=1> N;                          // number of answers
  int<lower=1> W;                          // number of women
  vector[N] y;
  array[N] int<lower=1, upper=W> woman;
  vector[N] age_c;                         // age - mean(age)
  vector[N] yr_c;                          // year - mean(year)
  int<lower=1> M;                          // number of basis functions (same for the three effects)
  int<lower=1> G_age;  int<lower=1> G_yr;  int<lower=1> G_coh;     // number of distinct values
  vector[G_age] x_age;  vector[G_yr] x_yr;  vector[G_coh] x_coh;   // distinct values, scaled to [-0.5, 0.5]
  vector<lower=0>[G_age] cnt_age;  vector<lower=0>[G_yr] cnt_yr;  vector<lower=0>[G_coh] cnt_coh;   // answers at each value
  real<lower=1> c_boundary;                // boundary factor: L = c_boundary * max(x)
  vector[G_age] age_g_c;                   // distinct ages minus mean(age)   (for the net effects)
  vector[G_yr]  yr_g_c;                    // distinct years minus mean(year)
  array[N] int<lower=1, upper=G_age> idx_age;
  array[N] int<lower=1, upper=G_yr>  idx_yr;
  array[N] int<lower=1, upper=G_coh> idx_coh;
  real y_mean;                             // mean of y (prior centre of the intercept)
  real<lower=0> ell_med;                   // prior median of the lengthscale (fraction of the range)
  real<lower=0> alpha_sd;                  // prior scale of the GP amplitudes
  real<lower=0> ell_sd;                    // prior sd of log(lengthscale) (0.3 = narrow)
  int<lower=0, upper=1> use_age;           // 1 = GP of age in the model, 0 = switched off (reduced model)
  int<lower=0, upper=1> use_yr;
  int<lower=0, upper=1> use_coh;
}
transformed data {
  real L_age = c_boundary * max(x_age);
  real L_yr = c_boundary * max(x_yr);
  real L_coh = c_boundary * max(x_coh);
  matrix[G_age, M] PHI_age = project_out(PHI_EQ(G_age, M, L_age, x_age), x_age, cnt_age);
  matrix[G_yr, M] PHI_yr = project_out(PHI_EQ(G_yr, M, L_yr, x_yr), x_yr, cnt_yr);
  matrix[G_coh, M] PHI_coh = project_out(PHI_EQ(G_coh, M, L_coh, x_coh), x_coh, cnt_coh);
}
parameters {
  real a0;
  real a1;                                 // per year of age
  real a2;                                 // per calendar year
  real<lower=0> alpha_age;  real<lower=0> alpha_yr;  real<lower=0> alpha_coh;
  real<lower=0> ell_age;  real<lower=0> ell_yr;  real<lower=0> ell_coh;   // fraction of the range (no upper bound)
  vector[M] z_age;  vector[M] z_yr;  vector[M] z_coh;
  vector[W] z_u;
  real<lower=0> sd_u;
  real<lower=0> sigma;
}
transformed parameters {
  vector[G_age] f_age = use_age * (PHI_age * (diagSPD_EQ(alpha_age, ell_age, L_age, M) .* z_age));
  vector[G_yr]  f_yr  = use_yr * (PHI_yr * (diagSPD_EQ(alpha_yr, ell_yr, L_yr, M) .* z_yr));
  vector[G_coh] f_coh = use_coh * (PHI_coh * (diagSPD_EQ(alpha_coh, ell_coh, L_coh, M) .* z_coh));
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
