#!/bin/bash
# Generates parameters_shp_apc.txt with one line per job: "<variable> <prior median lengthscale> <method> <model>"
# 4 variables x 3 lengthscales x 2 methods x 4 models = 96 jobs  (used by estimate_trend_shp_apc.job, --array=1-96)
#   variables : pd80 (children wanted), pp20 (women penalized in Switzerland),
#               pp21 (personally penalized), pp22 (in favour of more steps to promote women)
#   methods   : projection | conditioning  (how each GP is made free of a straight line)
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

Nlines=$(grep -c "" < ${filename})
echo "Generated $Nlines job configurations in ${filename}"
