# +++++++++++++++++++++++++++++ graph functions ++++++++++++++++++++++++++++++ #
# put everything related to using graph theory (for analyzing model structure) here

# Reshuffle the rows of a binary matrix to maximize diagonal matches (depends on clue)
rowreshuf = function(A) {

  B = A

  B[which(A == 0)] = 1e6 # convert into a cost problem

  assignment = order(clue::solve_LSAP(B)) # Hungarian assignment

  B = as.matrix(A[assignment, ])

  if (all(diag(B) != 0)) {
    return(list("matrix" = B, "order" = assignment))
  } else {
    stop("No reshuffling solution found!")
  }
}

# Group sccs into parallelizable levels
group_by_level = function(g) {

  glevels = rep(NA, length(g))

  # Get nodes with zero in-degree (no dependencies)
  zero_indegree = igraph::V(g)[igraph::degree(g, mode = "in") == 0]
  glevels[zero_indegree] = 0

  # BFS approach to assign levels based on dependencies
  queue = zero_indegree
  while (length(queue) > 0) {
    node  = queue[1]
    queue = queue[-1]

    # Find neighbors (children) of the current node
    children = igraph::neighbors(g, node, mode = "out")

    if (length(children) > 0) {
      for (i in seq_along(children)) {
        child = children[i]
        if (is.na(glevels[child])) {
          glevels[child] = max(glevels[igraph::neighbors(g, child, mode = "in")]) + 1
          queue = c(queue, child)
        }
      }
    }
  }
  return(glevels + 1)
}

# Partition a system of equations into a number of sequential systems
# J is a binary matrix (Jac: non-zeros as 1 and zeros as 0) with colnames holding the variable names
sccpart = function(J, calib_blocks = TRUE) {

  varnames = colnames(J)

  if (!calib_blocks) {
    colind = seq_len(ncol(J))
    names(colind) = varnames
    return(list(list("rowind" = seq_len(ncol(J)), "colind" = colind)))
  }

  tmp = rowreshuf(J)
  J   = tmp$matrix
  diag(J) = 0
  J_order = tmp$order

  # fill arrows (X1 -> X2 now means "X1 is required for X2")
  tJ = t(J)
  colnames(tJ) = varnames

  g  = igraph::graph_from_adjacency_matrix(tJ)
  gc = igraph::components(g, mode = "strong")

  # topological ordering of SCC-blocks
  scc_graph  = igraph::simplify(igraph::contract(g, gc$membership))
  scc_levels = group_by_level(scc_graph)
  scc_order  = igraph::V(scc_graph)[order(scc_levels)] # gives same result as igraph::topo_sort

  # a list, each list element represents a block ordered by when it should be computed in ascending order,
  #  containing the row and column indices
  out = list()
  counter = 0

  for (i in scc_order) {
    counter   = counter + 1
    tmp_memb  = gc$membership
    tmp_block = which(tmp_memb == i)
    out[[counter]] = list("rowind" = sort(J_order[tmp_block]), "colind" = tmp_block, "level" = scc_levels[counter])
  }

  attr(out, "graph") = g
  attr(out, "layout") = igraph::layout_with_fr(g)

  return(out)
}

# solve "minimum feedback arc set"-problem [remove as few connections as possible such that every node is a SCC]
# returns a matrix with 1s of edges that need to be removed
fas = function(A, use_approx_if_nodes_count = 100) {
  algo      = if (sum(A) < use_approx_if_nodes_count) "exact_ip" else "approx_eades"
  g         = igraph::graph_from_adjacency_matrix(as.matrix(A))
  result    = igraph::feedback_arc_set(g, algo = algo)
  g2        = igraph::delete_edges(g, result)
  A_acyclic = igraph::as_adjacency_matrix(g2, sparse = FALSE)
  return(A - A_acyclic)
}

eliminate_explicit = function(myceq, myvars) {

  nz_pot = findnonzero(myceq, myvars)
  tmp_resh = try(rowreshuf(nz_pot), silent = TRUE)
  if (inherits(tmp_resh, "try-error")) return(myceq)

  diag(tmp_resh$matrix) = 0
  myceq_resh = myceq[tmp_resh$order]

  expl_sol = mexplicit_solve(myceq_resh, myvars)
  has_expl_sol = !sapply(expl_sol, isFALSE)

  if (!any(has_expl_sol)) return(myceq)

  red_mat = tmp_resh$matrix[has_expl_sol, has_expl_sol]
  solvars = myvars[has_expl_sol]
  except = fas(red_mat)

  tmpvars = "__" %+% solvars %+% "__" # underscore counts as a word character in regex (i.e. respected by \b)

  replterms = expl_sol[has_expl_sol] |> unlist()
  nn = length(solvars)

  for (i in seq_along(solvars)) {
    solvar = solvars[i]
    tmpvar = tmpvars[i]
    ownpos = tmp_resh$order[which(has_expl_sol)[i]]
    myceq[-ownpos] = strrepl(myceq[-ownpos], "\\b" %+% solvar %+% "\\b", tmpvar)

    replpos = setdiff(1:nn, which(except[, i] == 1))
    replterms[replpos] = strrepl(replterms[replpos], "\\b" %+% solvar %+% "\\b", tmpvar)
  }

  myceq = c(myceq, tmpvars %+% " := " %+% replterms)
  myceq = auxrepl(myceq, getauxtable(myceq))
  myceq = sapply(myceq, Deriv::Simplify)

  return(myceq)
}

# convert binary matrix from direct dependencies to indirect dependencies
transitive_closure = function(B) {

  max_iter = 20L # do not support more than 20 levels of nested calls
  iter = 0

  repeat {
    iter = iter + 1L
    B_new = (B %*% B) > 0 | B   # boolean OR of B with B^2
    if (identical(B_new, B)) break
    if (iter > max_iter) stop("Too many nested user function calls!")
    B = B_new
  }
  storage.mode(B) = "logical"
  return(B)
}
