#!/usr/bin/env bash
# fetch_data.sh DIR: the real tables of the second study (sources and licences: README.md). Only data files are taken out of the archives, and
# nothing downloaded is run. DIR must be git-ignored: the data are not part of this repository.
set -eu; mkdir -p "$1"/{ihdp,acic,crime,causaldata}; cd "$1"
get() { curl -fsSL --max-time 120 -o "$1" "$2"; }
get ihdp/ihdp.RData https://raw.githubusercontent.com/vdorie/npci/master/examples/ihdp_sim/data/ihdp.RData
get acic/input_2016.RData https://raw.githubusercontent.com/vdorie/aciccomp/master/2016/data/input_2016.RData
get crime/crime.zip "https://archive.ics.uci.edu/static/public/183/communities+and+crime.zip"
unzip -o -q -d crime crime/crime.zip communities.data communities.names
get causaldata/c.tar.gz https://cran.r-project.org/src/contrib/causaldata_0.1.4.tar.gz
tar xzf causaldata/c.tar.gz -C causaldata causaldata/data/nsw_mixtape.rda causaldata/data/cps_mixtape.rda causaldata/LICENSE
sha256sum ihdp/ihdp.RData acic/input_2016.RData crime/communities.data causaldata/causaldata/data/*.rda
