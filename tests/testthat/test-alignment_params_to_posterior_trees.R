context("test-alignment_params_to_posterior_trees")

test_that("returns a multiPhylo", {

  if (!beautier::is_on_github_actions()) return()
  if (!beastier::is_beast2_installed()) return()

  alignment_params <- create_test_alignment_params()
  create_tral_file(
    phylogeny = ape::read.tree(text = "((A:1, B:1):1, C:2);"),
    alignment_params = alignment_params
  )
  expect_true(file.exists(alignment_params$fasta_filename))

  tracelog_filename <- tempfile(
    tmpdir = path.expand(rappdirs::user_cache_dir())
  )
  treelog_filename <- tempfile(
    tmpdir = path.expand(rappdirs::user_cache_dir())
  )
  experiment <- create_test_experiment(
    inference_model = beautier::create_test_inference_model(
      mcmc = beautier::create_test_mcmc(
        tracelog = beautier::create_test_tracelog(filename = tracelog_filename),
        treelog = beautier::create_test_treelog(filename = treelog_filename)
      )
    )
  )
  expect_true(!file.exists(tracelog_filename))
  expect_true(!file.exists(treelog_filename))

  trees <- alignment_params_to_posterior_trees(
    alignment_params = alignment_params,
    experiment = experiment
  )
  expect_equal("multiPhylo", class(trees))

  expect_true(file.exists(tracelog_filename))
  expect_true(file.exists(treelog_filename))
})
