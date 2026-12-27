# Seeded fits with the current defaults give the stored results bit for bit (fixtures/fingerprints.rds, made by
# fixtures/make_fingerprints.R), whatever the number of threads (the fits fix num_chains), compiler or platform. A difference means the results for a fixed
# seed changed: allowed only for a documented correctness fix, listed in NEWS.md, and then the fixture is regenerated.

test_that("seeded fits give the stored fingerprints", {
	source(test_path("fixtures", "fingerprint_fits.R"), local = TRUE)
	expected = readRDS(test_path("fixtures", "fingerprints.rds"))
	got = fingerprint_results()
	expect_setequal(names(got), setdiff(names(expected), "version"))
	for (name in names(got)){
		expect_identical(got[[name]], expected[[name]], info = paste(name, "(fingerprints of bartMachine", expected$version, ")"))
	}
})

test_that("the fingerprints do not depend on the number of threads", {
	old = bart_machine_num_cores()
	on.exit(set_bart_machine_num_cores(old, verbose = FALSE), add = TRUE)
	source(test_path("fixtures", "fingerprint_fits.R"), local = TRUE)
	expected = readRDS(test_path("fixtures", "fingerprints.rds"))
	for (cores in c(1L, 2L)){
		set_bart_machine_num_cores(cores, verbose = FALSE)
		got = fingerprint_results()
		for (name in setdiff(names(expected), "version")){
			expect_identical(got[[name]], expected[[name]], info = paste(name, "with", cores, "threads"))
		}
	}
})
