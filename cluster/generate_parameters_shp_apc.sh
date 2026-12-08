#!/bin/bash
# Generates parameters_shp_apc.txt with one line per job: "<variable> <prior median lengthscale> <method> <model>"
# 7 variables:  pd80 (children wanted), pd82 (ideal family size), pd91 (job preserves independence),
#               pd92 (child suffers with working mother), pp20 (women penalized in Switzerland),
#               pp21 (personally penalized), pp22 (in favour of more steps to promote women)
#
# 1) projection   : FULL model (age + period + cohort GPs without straight line, + slopes a1, a2),
#                   3 lengthscales (0.1, 0.3, 0.6)                       -> 7 x 3 = 21 jobs
# 2) conditioning : same specification as projection (the two are alternative ways of removing the
#                   straight line from the GPs)                            -> 7 x 3 = 21 jobs
# 3) unconstrained: plain GPs, no slopes, wide untruncated lengthscale prior (median 0.3), REDUCED models only
#                   (noage, noperiod, nocohort; the full model with 3 unconstrained GPs is not identified)
#                                                                          -> 7 x 3 = 21 jobs
# total 63 jobs  (used by estimate_trend_shp_apc.job, --array=1-63)

filename="parameters_shp_apc.txt"
rm -f ${filename}

# lines 1-36: first four variables (as first submitted); lines 37-63: added variables (the order of lines 1-36 must not change)
for vars in "pd80 pp20 pp21 pp22" "pd82 pd91 pd92"; do
  for method in projection conditioning; do
      for var in $vars; do
          for ell in 0.1 0.3 0.6; do
              echo "$var $ell $method full" >> ${filename}
          done
      done
  done

  for var in $vars; do
      for model in noage noperiod nocohort; do
          echo "$var 0.3 unconstrained $model" >> ${filename}
      done
  done
done

Nlines=$(grep -c "" < ${filename})
echo "Generated $Nlines job configurations in ${filename}"
