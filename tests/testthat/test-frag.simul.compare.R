set.seed(1)
g <- frag.simul.process(n.components=20, vertices=50,
                        disturbance=.15,
                        planar=FALSE,
                        verbose=FALSE)


test_that("the  initial graph to test 'frag.simul.compare()' hasn't changed", {
  params <- frag.get.parameters(g, "layer")
  expect_equal(as.numeric(params[1:3]), c(20, 50, 33))
  expect_equal(as.numeric(params[4:6]), c(.51, .53, .16))
})

# run frag.simul.compare:
res <- frag.simul.compare(g, layer.attr="layer", iter=60, verbose=FALSE)
  
  
test_that("frag.simul.compare has produced the requested number of valid graphs by hypothesis", {
  expect_equal(nrow(res$h1.data), 60)
  expect_equal(nrow(res$h2.data), 60)
})

test_that("frag.simul.compare comparison results are ok", {
  
  if (isNamespaceLoaded("RBGL")) { #  due to issues with RBGL on Win-build
    expect_equal(res$summary$`Obs. value/H1`, c("lower", "within", "within", "within", "within", "within", "within", "lower", "lower", "lower"))
    expect_equal(res$summary$`p.value`, c("0.4",  "0.14", "0.25", "0.36", "0.08", "0", "0", "0.52", "0.24", "0.17"))
  } else {
    expect_equal(res$summary$`Obs. value/H1`, c("lower", "within", "within", "within", "within", "within", "within", "lower", "lower", "lower"))
    expect_equal(res$summary$`p.value`, c("0.45",  "0.38", "0.39", "0.36", "0.09", "0.02", "0", "0.55", "0.25", "0.23"))
  }
})

test_that("frag.simul.compare graphs for H1 are ok", {
  if (isNamespaceLoaded("RBGL")) { #  due to install issues with RBGL on Win-build
    expect_equal(as.numeric(round(apply(res$h1.data, 2, mean), 2)),
                 c(36.27, 0.52, 0.51, 0.15, 0.13, 0.46, 0.40, 108.95, 2.02, 1.03))
  } else {
    expect_equal(as.numeric(round(apply(res$h1.data, 2, mean), 2)),
                 c(36.02, 0.50, 0.53, 0.14, 0.12, 0.38, 0.50, 105.02, 1.91, 0.88))
  }
})
# 
test_that("frag.simul.compare graphs for H2 are ok", {
  if (isNamespaceLoaded("RBGL")) { #  due to issues with RBGL on Win-build
expect_equal(as.numeric(round(apply(res$h2.data, 2, mean), 2)),
             c(36.02, 0.50, 0.53, 0.14, 0.12, 0.38, 0.50, 105.02, 1.91, 0.88))
  } else {
    expect_equal(round(apply(res$h2.data, 2, mean), 2),
                 c())
  }
})

