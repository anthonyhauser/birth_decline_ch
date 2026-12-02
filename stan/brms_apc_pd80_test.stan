// generated with brms 2.23.0
functions {
  /* Spectral density function of a Gaussian process
   * with squared exponential covariance kernel
   * Args:
   *   x: array of numeric values of dimension NB x D
   *   sdgp: marginal SD parameter
   *   lscale: vector of length-scale parameters
   * Returns:
   *   numeric vector of length NB of the SPD evaluated at 'x'
   */
  vector spd_gp_exp_quad(data array[] vector x, real sdgp, vector lscale) {
    int NB = dims(x)[1];
    int D = dims(x)[2];
    int Dls = rows(lscale);
    real constant = square(sdgp) * sqrt(2 * pi())^D;
    vector[NB] out;
    if (Dls == 1) {
      // one dimensional or isotropic GP
      real neg_half_lscale2 = -0.5 * square(lscale[1]);
      constant = constant * lscale[1]^D;
      for (m in 1:NB) {
        out[m] = constant * exp(neg_half_lscale2 * dot_self(x[m]));
      }
    } else {
      // multi-dimensional non-isotropic GP
      vector[Dls] neg_half_lscale2 = -0.5 * square(lscale);
      constant = constant * prod(lscale);
      for (m in 1:NB) {
        out[m] = constant * exp(dot_product(neg_half_lscale2, square(x[m])));
      }
    }
    return out;
  }


}
data {
  int<lower=1> N;  // total number of observations
  vector[N] Y;  // response variable
  // data related to GPs
  int<lower=1> Kgp_1;  // number of sub-GPs (equal to 1 unless 'by' was used)
  int<lower=1> Dgp_1;  // GP dimension
  // number of basis functions of an approximate GP
  int<lower=1> NBgp_1;
  // number of latent GP groups
  int<lower=1> Nsubgp_1;
  // indices of latent GP groups per observation
  array[N] int<lower=1> Jgp_1;
  // approximate GP basis matrices
  matrix[Nsubgp_1, NBgp_1] Xgp_1;
  // approximate GP eigenvalues
  array[NBgp_1] vector[Dgp_1] slambda_1;
  // data related to GPs
  int<lower=1> Kgp_2;  // number of sub-GPs (equal to 1 unless 'by' was used)
  int<lower=1> Dgp_2;  // GP dimension
  // number of basis functions of an approximate GP
  int<lower=1> NBgp_2;
  // number of latent GP groups
  int<lower=1> Nsubgp_2;
  // indices of latent GP groups per observation
  array[N] int<lower=1> Jgp_2;
  // approximate GP basis matrices
  matrix[Nsubgp_2, NBgp_2] Xgp_2;
  // approximate GP eigenvalues
  array[NBgp_2] vector[Dgp_2] slambda_2;
  // data related to GPs
  int<lower=1> Kgp_3;  // number of sub-GPs (equal to 1 unless 'by' was used)
  int<lower=1> Dgp_3;  // GP dimension
  // number of basis functions of an approximate GP
  int<lower=1> NBgp_3;
  // number of latent GP groups
  int<lower=1> Nsubgp_3;
  // indices of latent GP groups per observation
  array[N] int<lower=1> Jgp_3;
  // approximate GP basis matrices
  matrix[Nsubgp_3, NBgp_3] Xgp_3;
  // approximate GP eigenvalues
  array[NBgp_3] vector[Dgp_3] slambda_3;
  // data for group-level effects of ID 1
  int<lower=1> N_1;  // number of grouping levels
  int<lower=1> M_1;  // number of coefficients per level
  array[N] int<lower=1> J_1;  // grouping indicator per observation
  // group-level predictor values
  vector[N] Z_1_1;
  int prior_only;  // should the likelihood be ignored?
}
transformed data {
}
parameters {
  real Intercept;  // temporary intercept for centered predictors
  vector<lower=0>[Kgp_1] sdgp_1;  // GP standard deviation parameters
  array[Kgp_1] vector<lower=0>[1] lscale_1;  // GP length-scale parameters
  vector[NBgp_1] zgp_1;  // latent variables of the GP
  vector<lower=0>[Kgp_2] sdgp_2;  // GP standard deviation parameters
  array[Kgp_2] vector<lower=0>[1] lscale_2;  // GP length-scale parameters
  vector[NBgp_2] zgp_2;  // latent variables of the GP
  vector<lower=0>[Kgp_3] sdgp_3;  // GP standard deviation parameters
  array[Kgp_3] vector<lower=0>[1] lscale_3;  // GP length-scale parameters
  vector[NBgp_3] zgp_3;  // latent variables of the GP
  real<lower=0> sigma;  // dispersion parameter
  vector<lower=0>[M_1] sd_1;  // group-level standard deviations
  array[M_1] vector[N_1] z_1;  // standardized group-level effects
}
transformed parameters {
  vector[N_1] r_1_1;  // actual group-level effects
  // prior contributions to the log posterior
  real lprior = 0;
  r_1_1 = (sd_1[1] * (z_1[1]));
  lprior += student_t_lpdf(Intercept | 3, 2, 2.5);
  lprior += student_t_lpdf(sdgp_1 | 3, 0, 2.5)
    - 1 * student_t_lccdf(0 | 3, 0, 2.5);
  lprior += inv_gamma_lpdf(lscale_1[1][1] | 2.281254, 0.216768);
  lprior += student_t_lpdf(sdgp_2 | 3, 0, 2.5)
    - 1 * student_t_lccdf(0 | 3, 0, 2.5);
  lprior += inv_gamma_lpdf(lscale_2[1][1] | 2.86035, 0.388975);
  lprior += student_t_lpdf(sdgp_3 | 3, 0, 2.5)
    - 1 * student_t_lccdf(0 | 3, 0, 2.5);
  lprior += inv_gamma_lpdf(lscale_3[1][1] | 1.868193, 0.12058);
  lprior += student_t_lpdf(sigma | 3, 0, 2.5)
    - 1 * student_t_lccdf(0 | 3, 0, 2.5);
  lprior += student_t_lpdf(sd_1 | 3, 0, 2.5)
    - 1 * student_t_lccdf(0 | 3, 0, 2.5);
}
model {
  // likelihood including constants
  if (!prior_only) {
    // scale latent variables of the GP
    vector[NBgp_1] rgp_1 = sqrt(spd_gp_exp_quad(slambda_1, sdgp_1[1], lscale_1[1])) .* zgp_1;
    vector[Nsubgp_1] gp_pred_1 = Xgp_1 * rgp_1;
    // scale latent variables of the GP
    vector[NBgp_2] rgp_2 = sqrt(spd_gp_exp_quad(slambda_2, sdgp_2[1], lscale_2[1])) .* zgp_2;
    vector[Nsubgp_2] gp_pred_2 = Xgp_2 * rgp_2;
    // scale latent variables of the GP
    vector[NBgp_3] rgp_3 = sqrt(spd_gp_exp_quad(slambda_3, sdgp_3[1], lscale_3[1])) .* zgp_3;
    vector[Nsubgp_3] gp_pred_3 = Xgp_3 * rgp_3;
    // initialize linear predictor term
    vector[N] mu = rep_vector(0.0, N);
    mu += Intercept + gp_pred_1[Jgp_1] + gp_pred_2[Jgp_2] + gp_pred_3[Jgp_3];
    for (n in 1:N) {
      // add more terms to the linear predictor
      mu[n] += r_1_1[J_1[n]] * Z_1_1[n];
    }
    target += normal_lpdf(Y | mu, sigma);
  }
  // priors including constants
  target += lprior;
  target += std_normal_lpdf(zgp_1);
  target += std_normal_lpdf(zgp_2);
  target += std_normal_lpdf(zgp_3);
  target += std_normal_lpdf(z_1[1]);
}
generated quantities {
  // actual population-level intercept
  real b_Intercept = Intercept;
}

