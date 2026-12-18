# +++++++++++++++++++++++++++ unrolling functions ++++++++++++++++++++++++++++ #
# put functions related to loop unrolling (multidimensional variables)

# unrolls the model block
unrollmodel = function(stringvec, loopctrlobj, wordonly = TRUE) {

  if (is.null(stringvec)) return(NULL)

  out = NULL

  for (ii in seq_along(stringvec)) {
    if (any(is.na(loopctrlobj[[ii]]))) {
      out = c(out, stringvec[ii])
    } else {

      temp = loopctrlobj[[ii]]
      temp_grid = expand.grid(temp[, 2])
      colnames(temp_grid) = temp[, 1]

      for (jj in seq_len(nrow(temp_grid))) {
        temp_repl = stringvec[ii]
        for (kk in seq_len(ncol(temp_grid))) {
          if (wordonly) {
            temp_repl = strrepl(temp_repl, "\\b" %+% colnames(temp_grid)[kk] %+% "\\b", as.character(temp_grid[jj, kk])) |> evalbrackets()
          } else {
            temp_repl = mathrepl(temp_repl, colnames(temp_grid)[kk], as.character(temp_grid[jj, kk])) |> evalbrackets()
          }
        }
        out = c(out, temp_repl)
      }
    }
  }
  return(out)

}

# unrolls the var names (steady state notation)
unrollvars = function(stringvec, modelstring) {

  unrolledvar = NULL

  for (ii in seq_along(stringvec)) {

    temp_var = unique(unlist(strextr(paste0(modelstring, collapse = " "), "\\b" %+% stringvec[ii] %+% "\\[[a-z0-9\\+\\-,\\s]*\\]")))

    # remove time
    temp_var = strrepl(temp_var, ",\\s*tt\\s*[\\+\\-]*\\s*[0-9]*\\]", "\\]")
    temp_var = strrepl(temp_var, "\\[tt\\s*[\\+\\-]*\\s*[0-9]*\\]", "")

    # remove tend
    temp_var = strrepl(temp_var, ",\\s*tend\\s*\\]", "\\]")
    temp_var = strrepl(temp_var, "\\[tend]", "")

    unrolledvar = c(unrolledvar, unique(temp_var))

  }
  unrolledvar0 = strrepl(unrolledvar, "\\[", "0\\[")
  no_ind       = !mathdet(unrolledvar0, "[")
  unrolledvar0[no_ind] = paste0(unrolledvar0[no_ind], "0")

  out = data.frame("ss_name" = unrolledvar, "calib_name" = unrolledvar0)

  return(out)

}

unrollbounds = function(bounds, namecode) {

  if (nrow(bounds) == 0) return(bounds)

  var = namecode$name |> strip_ind()
  keys = data.frame("var" = var, "ss_name" = namecode[, c("ss_name")])

  key_list = split(keys$ss_name, keys$var)

  # Check that var and slack.eq have matching numbers of ss_names
  n_var   = lengths(key_list[bounds$var])
  n_slack = lengths(key_list[bounds$slack.eq])

  if (any(n_var != n_slack)) {
    bad = which(n_var != n_slack)

    stop("Different numbers of ss_name values for var and slack.eq ",
         "in bounds row(s): ", paste(bad, collapse = ", "))
  }

  result = bounds[rep(seq_len(nrow(bounds)), n_var), , drop = FALSE]
  result$var = unlist(key_list[bounds$var], use.names = FALSE)
  result$slack.eq = unlist(key_list[bounds$slack.eq], use.names = FALSE)

  rownames(result) = NULL

  return(result)
}