#!/bin/bash
# Generates parameters_shp_apc.txt with one line per job: "<variable> <prior median lengthscale> <method>"
# 4 SHP variables x 3 prior lengthscales x 2 methods = 24 jobs  (used by estimate_trend_shp_apc.job, --array=1-24)
#   pd80 : total number of children wanted
#   pp20 : women in general penalized (Switzerland)
#   pp21 : personally penalized vs opposite sex
#   pp22 : in favour of more steps to promote women
# methods (how each GP is made free of a straight line):
#   projection   : stan/apc_gp_constrained.stan  (basis projected orthogonal to a constant and a line)
#   conditioning : stan/apc_gp_conditioned.stan  (GP conditioned on the two linear constraints)

filename="parameters_shp_apc.txt"
rm -f ${filename}

for var in pd80 pp20 pp21 pp22; do
    for ell in 0.1 0.3 0.6; do
        for method in projection conditioning; do
            echo "$var $ell $method" >> ${filename}
        done
    done
done

Nlines=$(grep -c "" < ${filename})
echo "Generated $Nlines job configurations in ${filename}"
