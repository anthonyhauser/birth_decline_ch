#!/bin/bash
# Generates parameters_shp_apc.txt with one line per job: "<variable> <prior median lengthscale> <method> <model>"
# projection / conditioning: 4 variables x 3 lengthscales x 2 methods x 4 models = 96 jobs
# unconstrained (plain GPs, no slopes, wide untruncated lengthscale prior; median 0.3): REDUCED models only
#   (noage, noperiod, nocohort: two GPs, identified). The full model with 3 unconstrained GPs is not identified.
#   4 variables x 3 models = 12 jobs
# total 108 jobs  (used by estimate_trend_shp_apc.job, --array=1-108)
#   variables : pd80 (children wanted), pp20 (women penalized in Switzerland),
#               pp21 (personally penalized), pp22 (in favour of more steps to promote women)
#   methods   : projection | conditioning  (how each GP is made free of a straight line, + slopes a1, a2) | unconstrained
#   models    : full (age + period + cohort GPs) | noage | noperiod | nocohort (that GP switched off)
# Models are compared by their log-likelihood WITHIN the same variable, lengthscale and method.
# To run fewer jobs, delete lines from parameters_shp_apc.txt and change --array in the job file accordingly.

filename="parameters_shp_apc.txt"
rm -f ${filename}

for var in pd80 pp20 pp21 pp22; do
    for ell in 0.1 0.3 0.6; do
        for method in projection conditioning; do
            for model in full noage noperiod nocohort; do
                echo "$var $ell $method $model" >> ${filename}
            done
        done
    done
done

# unconstrained GPs: one (wide) prior only
for var in pd80 pp20 pp21 pp22; do
    for model in noage noperiod nocohort; do
        echo "$var 0.3 unconstrained $model" >> ${filename}
    done
done

Nlines=$(grep -c "" < ${filename})
echo "Generated $Nlines job configurations in ${filename}"
