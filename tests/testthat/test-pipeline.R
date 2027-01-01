inst <- test_instances$p7_chao
k <- 4
L <- 100

length_of <- function(route) sum(inst$dst[embed(route, 2)])

set.seed(33)
info <- generate_information(inst, r = 20)
p_inst <- prepare_instance(inst, generate_variances(inst), info)

test_that("an initial route starts at the source and stays within range", {
  route <- suppressMessages(initial_route2(p_inst, L, info))$route
  expect_equal(route[1], 1)
  expect_equal(tail(route, 1), 1)
  expect_lte(length_of(route), L)
})

test_that("zones, starting routes and updated routes fit together", {
  # the settings from the experiment; this seed gives a usable zoning in the first attempt
  set.seed(1)
  info <- generate_information(inst, r = 20)
  p_inst <- prepare_instance(inst, generate_variances(inst), info)
  zones <- suppressMessages(rb_clustering(
    p_inst, L = 125, k, num_routes = 100, info, top_percentile = .5, weigthed = FALSE
  ))$zones
  expect_length(zones, k)
  # no point belongs to two zones, except the source
  expect_false(any(duplicated(unlist(lapply(zones, setdiff, 1)))))

  starting <- suppressMessages(starting_routes(inst, zones, L))
  updated <- suppressMessages(update_routes2(p_inst, zones, L, k, starting, info))
  expect_length(updated$routes, k)
  for (i in seq_len(k)) {
    expect_true(all(updated$routes[[i]] %in% zones[[i]]))
    expect_lte(length_of(updated$routes[[i]]), L + 1e-8)
  }
})

test_that("local search improves on the greedy clustering", {
  clust <- suppressMessages(clustering(
    inst, k, L = 80, eps = 0, variances = NULL, info, cluster_method = "local_search", alpha = 1
  ))
  objective <- clust$plot_data$obj[1:(clust$plot_data$iter_max + 1)]
  expect_lt(tail(objective, 1), objective[1])
})
