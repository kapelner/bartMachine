# bartMan up to 0.2.1 reads the Java object that models had before bartMachine 2.0.0. This puts the change proposed to its maintainer
# (scripts/revdep/maintainer_notes_2.0.0.md) into the loaded package, for this session only. Remove once bartMan supports 2.0.0.
if (requireNamespace("bartMan", quietly = TRUE) && packageVersion("bartMan") <= "0.2.1") {
  utils::assignInNamespace("extract_raw_node_dataSP", function(bart_machine, g, iter) bartMachine::extract_raw_node_data(bart_machine, g), "bartMan")
}
