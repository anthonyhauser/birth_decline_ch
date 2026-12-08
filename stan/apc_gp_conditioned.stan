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
  // HSGP, squared-exponential kernel: square root of the spectral density at the M frequencies, and the sine basis on [-L, L]
  vector diagSPD_EQ(real alpha, real rho, real L, int M) {
    return alpha * sqrt(sqrt(2 * pi()) * rho) * exp(-0.25 * square(rho * pi() / 2 / L) * square(linspaced_vector(M, 1, M)));
  }
  matrix PHI_EQ(int N, int M, real L, vector x) {
    return sin(diag_post_multiply(rep_matrix(pi() / (2 * L) * (x + L), M), linspaced_vector(M, 1, M))) / sqrt(L);
  }
  // the two linear constraints on the basis weights: C = A' W PHI (2 x M), A = [1, x], W = number of answers at each x
  matrix constraint_matrix(matrix PHI, vector x, vector cnt) {
    return append_col(rep_vector(1, rows(PHI)), x)' * diag_pre_multiply(cnt, PHI);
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
  int<lower=1> M;                          // number of basis functions (same for the three effects)
  int<lower=1> G_age;  int<lower=1> G_yr;  int<lower=1> G_coh;     // number of distinct values
  vector[G_age] x_age;  vector[G_yr] x_yr;  vector[G_coh] x_coh;   // distinct values, scaled to [-0.5, 0.5]
  vector<lower=0>[G_age] cnt_age;  vector<lower=0>[G_yr] cnt_yr;  vector<lower=0>[G_coh] cnt_coh;   // answers at each value
  real<lower=1> c_boundary;                // boundary factor: L = c_boundary * max(x)
  int<lower=1> K_age;  int<lower=1> K_yr;  int<lower=1> K_coh;     // number of values of the yearly grids
  vector[K_age] x_new_age;  vector[K_yr] x_new_yr;  vector[K_coh] x_new_coh;   // yearly grids, same scaling as x_*
  vector[K_age] age_new_c;                 // grid ages minus mean(age)   (for the net effects on the grid)
  vector[K_yr]  yr_new_c;                  // grid years minus mean(year)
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
transformed data {
  real L_age = c_boundary * max(x_age);
  real L_yr = c_boundary * max(x_yr);
  real L_coh = c_boundary * max(x_coh);
  matrix[G_age, M] PHI_age = PHI_EQ(G_age, M, L_age, x_age);
  matrix[G_yr, M] PHI_yr = PHI_EQ(G_yr, M, L_yr, x_yr);
  matrix[G_coh, M] PHI_coh = PHI_EQ(G_coh, M, L_coh, x_coh);
  matrix[K_age, M] PHI_new_age = PHI_EQ(K_age, M, L_age, x_new_age);
  matrix[K_yr, M] PHI_new_yr = PHI_EQ(K_yr, M, L_yr, x_new_yr);
  matrix[K_coh, M] PHI_new_coh = PHI_EQ(K_coh, M, L_coh, x_new_coh);
  matrix[2, M] C_age = constraint_matrix(PHI_age, x_age, cnt_age);
  matrix[2, M] C_yr = constraint_matrix(PHI_yr, x_yr, cnt_yr);
  matrix[2, M] C_coh = constraint_matrix(PHI_coh, x_coh, cnt_coh);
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
  vector[G_age] f_age = use_age * (PHI_age * cond_beta(z_age, square(diagSPD_EQ(alpha_age, ell_age, L_age, M)), C_age));
  vector[G_yr]  f_yr  = use_yr * (PHI_yr * cond_beta(z_yr, square(diagSPD_EQ(alpha_yr, ell_yr, L_yr, M)), C_yr));
  vector[G_coh] f_coh = use_coh * (PHI_coh * cond_beta(z_coh, square(diagSPD_EQ(alpha_coh, ell_coh, L_coh, M)), C_coh));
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
  // yearly grids (ages, years, birth years without gaps): GP, net effect (slope + GP) and net effect with the intercept
  vector[M] b_age = cond_beta(z_age, square(diagSPD_EQ(alpha_age, ell_age, L_age, M)), C_age);
  vector[M] b_yr = cond_beta(z_yr, square(diagSPD_EQ(alpha_yr, ell_yr, L_yr, M)), C_yr);
  vector[M] b_coh = cond_beta(z_coh, square(diagSPD_EQ(alpha_coh, ell_coh, L_coh, M)), C_coh);
  vector[K_age] f_age_new = use_age * (PHI_new_age * b_age);
  vector[K_yr]  f_yr_new  = use_yr * (PHI_new_yr * b_yr);
  vector[K_coh] f_coh_new = use_coh * (PHI_new_coh * b_coh);
  vector[K_age] net_age_new = a1 * age_new_c + f_age_new;
  vector[K_yr]  net_yr_new  = a2 * yr_new_c + f_yr_new;
  vector[K_coh] net_coh_new = f_coh_new;
  vector[K_age] int_age_new = a0 + net_age_new;
  vector[K_yr]  int_yr_new  = a0 + net_yr_new;
  vector[K_coh] int_coh_new = a0 + net_coh_new;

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
