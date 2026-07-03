test_that("build_network works", {
  graph=build_network("Lise Vaudor",
                      data_dir="../../inst/data_HALtere",
                      type="people",number_of_nodes=200)
  expect_true(class(graph)=="list")
  expect_true(all(names(graph)==c("nodes","edges")))
})

test_that("plot_network works", {
  graph=build_network("Lise Vaudor",
                      data_dir="../../inst/data_HALtere",
                      type="people",number_of_nodes=200)
  plot=plot_network(graph)
  expect_true("plotly" %in% class(plot))
})

