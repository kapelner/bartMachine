# The numbers of a text fixture as doubles that are the same on every platform: its .rds copy if there is one
# (fixtures/make_exact_copies.R explains why: R's parse of decimal text is not correctly rounded where long double is double, as on
# Apple's ARM processors), else read(path).
exact_fixture = function(path, read){
  copy = sub("(\\.txt\\.gz|\\.csv)$", ".rds", path)
  if (file.exists(copy)) readRDS(copy) else read(path)
}
