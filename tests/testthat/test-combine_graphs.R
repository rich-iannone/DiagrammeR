# Combining two graph objects into a single graph object

test_that("graphs can be combined", {

  # Create two simple graphs
  nodes_1 <- create_node_df(n = 10)

  edges_1 <-
    create_edge_df(
      from = 1:9,
      to = 2:10)

  graph_1 <-
    create_graph(
      nodes_df = nodes_1,
      edges_df = edges_1)

  nodes_2 <- create_node_df(n = 10)

  edges_2 <-
    create_edge_df(
      from = 1:9,
      to = 2:10)

  graph_2 <-
    create_graph(
      nodes_df = nodes_2,
      edges_df = edges_2)

  # Combine the two graphs
  combined_graph_1 <-
    combine_graphs(graph_1, graph_2)

  # Expect a graph object of class `dgr_graph`
  expect_s3_class(
    combined_graph_1, "dgr_graph")

  # Expect that names in graph object match a
  # prescribed set of names
  expect_in(
    names(combined_graph_1),
    c(
      "graph_info",
      "nodes_df",
      "edges_df",
      "global_attrs",
      "directed",
      "last_node",
      "last_edge",
      "node_selection",
      "edge_selection",
      "cache",
      "graph_actions",
      "graph_log"
    )
  )

  # Expect that the `global_attrs` graph component
  # is not NULL
  expect_false(is.null(combined_graph_1$global_attrs))

  # Expect that the `is_graph_directed()` function
  # will return TRUE
  expect_true(is_graph_directed(combined_graph_1))

  # Expect that the `nodes_df` df has 3 columns
  expect_equal(
    ncol(combined_graph_1$nodes_df), 3)

  # Expect that the `nodes_df` df has 20 rows
  expect_equal(
    nrow(combined_graph_1$nodes_df), 20)

  # Expect that the `edges_df` df has 4 columns
  expect_equal(
    ncol(combined_graph_1$edges_df), 4)

  # Expect that the `edges_df` df has 18 rows
  expect_equal(
    nrow(combined_graph_1$edges_df), 18)
})

test_that("graphs with labeled edges can be combined", {

  a_graph <-
    create_graph(
      nodes_df = create_node_df(2),
      edges_df = create_edge_df(1, 2, label = "y"))

  b_graph <-
    create_graph(
      nodes_df = create_node_df(2),
      edges_df = create_edge_df(1, 2, label = "n"))

  c_graph <- combine_graphs(a_graph, b_graph)

  expect_s3_class(c_graph, "dgr_graph")
  expect_equal(c_graph$edges_df$id, c(1L, 2L))
  expect_equal(c_graph$edges_df$from, c(1L, 3L))
  expect_equal(c_graph$edges_df$to, c(2L, 4L))
  expect_equal(c_graph$edges_df$label, c("y", "n"))

  # Combining when only `y` has labeled edges preserves labels
  unlabeled_x <-
    create_graph(
      nodes_df = create_node_df(2),
      edges_df = create_edge_df(1, 2))

  combined_xy <- combine_graphs(unlabeled_x, b_graph)
  expect_equal(combined_xy$edges_df$label, c(NA_character_, "n"))

  # Shared node and edge attribute names do not collide or overwrite edge attrs
  a_rich <-
    create_graph(
      nodes_df = create_node_df(
        2, type = "node_a", label = c("N1", "N2"), color = "blue"),
      edges_df = create_edge_df(
        1, 2, type = "edge_a", label = "y", color = "black"))

  b_rich <-
    create_graph(
      nodes_df = create_node_df(
        2, type = "node_b", label = c("N3", "N4"), color = "red"),
      edges_df = create_edge_df(
        1, 2, type = "edge_b", label = "n", color = "green"))

  c_rich <- combine_graphs(a_rich, b_rich)

  expect_equal(c_rich$nodes_df$type, c("node_a", "node_a", "node_b", "node_b"))
  expect_equal(c_rich$nodes_df$label, c("N1", "N2", "N3", "N4"))
  expect_equal(c_rich$nodes_df$color, c("blue", "blue", "red", "red"))
  expect_equal(c_rich$edges_df$type, c("edge_a", "edge_b"))
  expect_equal(c_rich$edges_df$label, c("y", "n"))
  expect_equal(c_rich$edges_df$color, c("black", "green"))
})
