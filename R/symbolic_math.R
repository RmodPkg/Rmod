# +++++++++++++++++++++++++ symbolic math functions ++++++++++++++++++++++++++ #
# put all functions related to symbolic math

# helper functions -----------------------------------------------

is_additive = function(expr) {
  is.call(expr) && (expr[[1]] == as.name("+") || expr[[1]] == as.name("-"))
}

is_multiplicative = function(expr) {
  is.call(expr) && (expr[[1]] == as.name("*") || expr[[1]] == as.name("/"))
}

sum_of = function(li) {
  if (length(li) == 0L) return(0)
  Reduce(function(a, b) call("+", a, b), li)
}

as_lang = function(expr) {
    if (is.character(expr)) parse(text = expr)[[1]]
    else if (is.expression(expr)) expr[[1]]
    else expr
}

is_num = function(e, val = NULL) {
  ok = is.numeric(e) && length(e) == 1L
  if (ok && !is.null(val)) ok = e == val
  ok
}

terms_of = function(e) {
  if (is.call(e) && length(e) == 3L && identical(e[[1L]], as.symbol("+")))
    c(terms_of(e[[2L]]), terms_of(e[[3L]]))
  else
    list(e)
}

mul2 = function(a, b) {
  if (is_num(a, 1)) return(b)
  if (is_num(b, 1)) return(a)
  call("*", a, b)
}

mul_expand = function(a, b) {
  sum_of(unlist(lapply(terms_of(a),
  function(ta) lapply(terms_of(b), function(tb) mul2(ta, tb))), recursive = FALSE))
}

# cancel terms ------------------------------------------------------------

cancel_terms = function(string) {

  expr = safe_simplify(str2lang(string[1]))

  if (is_multiplicative(expr)) {
    if (is_additive(expr[[2]]) && !is_additive(expr[[3]])) {
      expr = expr[[2]]
    } else if (!is_additive(expr[[2]]) && is_additive(expr[[3]])) {
      expr = expr[[3]]
    }
  }
  return(deparse0(expr))
}

# expand_collect ----------------------------------------------------------
# makes sure that Deriv::Simplify will collect terms w.r.t. the desired variable
expand_collect = function(expr, var, as.string = is.character(expr)) {
  e  = expand_expr(expr)
  tl = terms_of(e)
  has = vapply(tl, function(t) var %in% all.vars(t), logical(1))
  res = safe_simplify(sum_of(c(tl[has], tl[!has])))
  return(if (as.string) deparse0(res) else res)
}

expand_expr = function(expr) {
  e = as_lang(expr)
  ex = function(e) {
    if (!is.call(e)) return(e)
    op = as.character(e[[1L]])

    if (op == "(") return(ex(e[[2L]]))

    if (op %in% c("+", "-") && length(e) == 2L) {
      a = ex(e[[2L]])
      return(if (op == "-") mul_expand(-1, a) else a)
    }
    if (op %in% c("+", "-") && length(e) == 3L) {
      a = ex(e[[2L]]); b = ex(e[[3L]])
      if (op == "-") b = mul_expand(-1, b)
      return(call("+", a, b))
    }
    if (op == "*" && length(e) == 3L)
      return(mul_expand(ex(e[[2L]]), ex(e[[3L]])))
    if (op == "/" && length(e) == 3L) {
      a = ex(e[[2L]]); b = ex(e[[3L]])
      return(sum_of(lapply(terms_of(a), function(t) call("/", t, b))))
    }
    if (op == "^" && length(e) == 3L && is_num(e[[3L]]) &&
        e[[3L]] >= 0 && e[[3L]] %% 1 == 0) {
      base = ex(e[[2L]]); n = e[[3L]]
      res = 1
      for (i in seq_len(n)) res = mul_expand(res, base)
      return(res)
    }
    e[-1L] = lapply(as.list(e)[-1L], ex)
    return(e)
  }
  return(ex(e))
}

# explicit_solve ----------------------------------------------------------

# explicitly solve equation of form: F(x) = 0 [just pass F(x) as argument]
# for x, returns FALSE if not solvable
explicit_solve = function(equation, var, .simplify = TRUE, .expand_collect = TRUE) {
  if (.expand_collect) equation[1] = expand_collect(equation[1], var[1])
  layers = extract_layers(str2lang(equation[1]), str2lang(var[1]))
  if (isFALSE(layers)) return(FALSE)
  result = invert_layers(layers)
  if (.simplify) result = safe_simplify(result) |> safe_simplify() # simplify twice!
  return(deparse0(result))
}

# vectorized version of explicit_solve
mexplicit_solve = function(equations, vars, .simplify = TRUE) {

  if (length(equations) != length(vars)) stop("Arguments are of incompatible lengths!")

  out = mapply(function(eq, var) explicit_solve(eq, var, .simplify = .simplify),
          equations, vars, SIMPLIFY = FALSE)

  names(out) = vars
  return(out)
}

# extract_layers ----------------------------------------------------------

# extract pieces of the following functional form: f(a * g(x)^b + y)
# - potentially recursive
# - f() can only be a pre-defined invertible function: log(x), exp(x), sqrt(x), (x), x [= identity]
# - g() is f() in the next nested call
extract_layers = function(expr, x, layers = list()) {

  expr = normalize(expr)

  fw = extract_f_wrapper(expr)
  if (isFALSE(fw)) {
    return(FALSE)
  }

  f     = fw$f
  inner = fw$inner

  agby = extract_a_times_g_pow_b_plus_y(inner, x)
  if (isFALSE(agby)) {
    return(FALSE)
  }

  a = agby$a
  b = agby$b
  y = agby$y
  g = agby$g

  if (is_trivial_layer(f, a, b, y, g, x)) {
    return(layers)
  }

  layer = list(
    f = f,
    a = a,
    b = b,
    y = y
  )

  return(extract_layers(
    expr   = g,
    x      = x,
    layers = c(layers, list(layer))
  ))
}

extract_a_times_g_pow_b_plus_y = function(expr, x) {

  expr = normalize(expr)

  terms = terms_of(expr)

  x_terms = vapply(terms, contains_x, logical(1), x = x)

  ## Exactly one x-containing term required
  if (sum(x_terms) != 1) return(FALSE)

  gx_term = terms[[which(x_terms)]]
  y_terms = terms[!x_terms]

  agb = extract_a_times_g_pow_b(gx_term, x)
  if (is.null(agb)) return(FALSE)

  return(list(
    a = agb$a,
    b = agb$b,
    y = sum_of(y_terms),
    g = agb$g
  ))
}

extract_a_times_g_pow_b = function(expr, x) {

  ## Case 0: unwrap parentheses
  if (is.call(expr) && expr[[1]] == as.name("(")) {
    return(extract_a_times_g_pow_b(expr[[2]], x))
  }

  ## Case 1: g(x)^b or g(x)
  gb = extract_g_pow_b(expr, x)
  if (!is.null(gb)) {
    return(list(
      a = 1,
      b = gb$b,
      g = gb$g
    ))
  }

  ## Case 2: a * g(x)^b
  if (is.call(expr) && expr[[1]] == as.name("*")) {
    lhs = expr[[2]]
    rhs = expr[[3]]

    if (!contains_x(lhs, x) && contains_x(rhs, x)) {
      gb = extract_g_pow_b(rhs, x)
      if (is.null(gb)) {
        ## If extract_g_pow_b fails, try recursively applying extract_a_times_g_pow_b
        inner = extract_a_times_g_pow_b(rhs, x)
        if (is.null(inner)) return(NULL)
        ## Multiply the coefficients: outer * inner
        return(list(a = call("*", lhs, inner$a), b = inner$b, g = inner$g))
      }
      return(list(a = lhs, b = gb$b, g = gb$g))
    }

    if (!contains_x(rhs, x) && contains_x(lhs, x)) {
      gb = extract_g_pow_b(lhs, x)
      if (is.null(gb)) {
        ## If extract_g_pow_b fails, try recursively applying extract_a_times_g_pow_b
        inner = extract_a_times_g_pow_b(lhs, x)
        if (is.null(inner)) return(NULL)
        ## Multiply the coefficients: inner * outer
        return(list(a = call("*", inner$a, rhs), b = inner$b, g = inner$g))
      }
      return(list(a = rhs, b = gb$b, g = gb$g))
    }
  }

  return(NULL)
}

extract_g_pow_b = function(expr, x) {

  ## Case 0: unwrap parentheses
  if (is.call(expr) && expr[[1]] == as.name("(")) {
    return(extract_g_pow_b(expr[[2]], x))
  }

  ## Case 1: identity g(x) = x
  if (identical(expr, x)) {
    return(list(
      g = x,
      b = 1
    ))
  }

  ## Case 2: functional atom g(x)
  if (is_functional_atom(expr)) {
    return(list(
      g = expr,
      b = 1
    ))
  }

  ## Case 2b: additive expression g(x) (e.g., 1 + y)
  if (is_additive(expr)) {
    return(list(
      g = expr,
      b = 1
    ))
  }

  ## Case 3: g(x)^b
  if (is.call(expr) &&
      expr[[1]] == as.name("^") &&
      !contains_x(expr[[3]], x)) {

    base = expr[[2]]

    ## base can be x or a functional atom
    if (identical(base, x) || is_functional_atom(base)) {
      return(list(
        g = base,
        b = expr[[3]]
      ))
    }
  }

  return(NULL)
}

# iterate normalization until no further change
normalize = function(expr, max_iter = 10) {
  for (i in seq_len(max_iter)) {
    new_expr = normalize_expr(expr)
    if (identical(new_expr, expr)) return(expr)
    expr = new_expr
  }
  stop("Normalization did not converge")
}

normalize_expr = function(expr) {

  # Atoms remain unchanged
  if (!is.call(expr)) return(expr)

  op = expr[[1]]

  ## Unwrap unnecessary parentheses
  if (op == as.name("(") && length(expr) == 2) {
    return(normalize_expr(expr[[2]]))
  }

  ## Unary minus: -u -> (-1) * u
  if (op == as.name("-") && length(expr) == 2) {
    return(call(
      "*",
      -1,
      normalize_expr(expr[[2]])
    ))
  }

  ## Binary subtraction: u - v -> u + (-1)*v
  if (op == as.name("-") && length(expr) == 3) {
    return(call(
      "+",
      normalize_expr(expr[[2]]),
      call("*", -1, normalize_expr(expr[[3]]))
    ))
  }

  ## Division: u / v -> u * v^(-1)
  if (op == as.name("/")) {
    return(call(
      "*",
      normalize_expr(expr[[2]]),
      call("^", normalize_expr(expr[[3]]), -1)
    ))
  }

  ## Power normalization
  if (op == as.name("^")) {
    base = normalize_expr(expr[[2]])
    exp  = normalize_expr(expr[[3]])

    ## Case 1: (x^b)^c -> x^(b*c)
    if (is.call(base) &&
        base[[1]] == as.name("^")) {

      return(call(
        "^",
        base[[2]],
        call("*", base[[3]], exp)
      ))
    }

    ## Case 2: (-x)^b -> (-1)^b * x^b
    if (is.call(base) &&
        base[[1]] == as.name("*") &&
        identical(base[[2]], -1)) {

      return(call(
        "*",
        call("^", -1, exp),
        call("^", base[[3]], exp)
      ))
    }

    ## Case 3: (a * x * ...)^c -> a^c * x^c * ...
    if (is.call(base) &&
        base[[1]] == as.name("*")) {

      terms = lapply(as.list(base)[-1], function(t) call("^", t, exp))
      return(Reduce(function(a, b) call("*", a, b), terms))
    }

    ## Case 4: (x / a)^c -> x^c * a^(-c)
    if (is.call(base) &&
        base[[1]] == as.name("/")) {

      return(call(
        "*",
        call("^", base[[2]], exp),
        call("^", base[[3]], call("*", -1, exp))
      ))
    }

    return(call("^", base, exp))
  }

  ## Default: recurse structurally
  as.call(c(op, lapply(as.list(expr)[-1], normalize_expr)))
}

extract_f_wrapper = function(expr) {

  ## Case 1: top-level functional atom
  if (is_functional_atom(expr)) {
    fname = as.character(expr[[1]])

    ## Whitelisted -> unwrap
    if (fname %in% invertible_funs) {
      return(list(
        f = fname,
        inner = expr[[2]]
      ))
    }

    ## Functional atom but not invertible
    return(FALSE)
  }

  ## Case 2: no functional atom -> identity
  list(
    f = "identity",
    inner = expr
  )
}

# invert layers -----------------------------------------------------------

invert_layers = function(layers, rhs = quote(0)) {

  if (length(layers) == 0) {
    return(rhs)
  }

  z = rhs

  for (layer in layers) {

    f = layer$f
    a = layer$a
    b = layer$b
    y = layer$y

    ## Invert f
    if (!f %in% names(inverse_funs)) {
      stop(paste("No inverse defined for function:", f))
    }

    z = inverse_funs[[f]](z)

    ## Invert a * x^b + y
    z = invert_affine_power(z, a, b, y)
  }

  return(z)
}

invert_affine_power = function(z, a, b, y) {

  if ((b == 1) && (a == 1) && (y == 0))
    return(if (z == 0) quote(0) else z)

  if ((b == 1) && (a == 1) && (y != 0))
    return(call_z_y(z, y))

  if ((b == 1) && (a != 1) && (y == 0))
    return(call("/", z, a))

  if ((b == 1) && (a != 1) && (y != 0))
    return(call("/", call_z_y(z, y), a))

  if ((b != 1) && (a == 1) && (y == 0))
    return(call("^", z, call("/", 1, b)))

  if ((b != 1) && (a == 1) && (y != 0))
    return(call("^", call_z_y(z, y), call("/", 1, b)))

  if ((b != 1) && (a != 1) && (y == 0))
    return(call("^", call("/", z, a), call("/", 1, b)))

  if ((b != 1) && (a != 1) && (y != 0))
    return(call("^", call("/", call_z_y(z, y), a), call("/", 1, b)))

  stop("Logical error: Not all cases covered!")

}

call_z_y = function(z, y) if (identical(z, 0) || identical(z, quote(0))) call("-", y) else call("-", z, y)

# helper functions for explicit_solve -------------------------------------

is_functional_atom = function(expr) {
  is.call(expr) &&
    !(as.character(expr[[1]]) %in% allowed_ops("arith"))
}

invertible_funs = c("log", "exp", "sqrt", "identity", "(")

inverse_funs = list(
  log      = function(z) call("exp", z),
  exp      = function(z) call("log", z),
  sqrt     = function(z) call("^", z, 2),
  identity = function(z) z,
  "("      = function(z) call("(", z)
)

contains_x = function(expr, x) {
  if (is.name(expr)) {
    return(identical(expr, x))
  } else if (is.atomic(expr)) {
    return(FALSE)
  } else {
    return(any(vapply(as.list(expr), contains_x, logical(1), x = x)))
  }
}

is_trivial_layer = function(f, a, b, y, g, x) {
  identical(f, "identity") &&
    identical(a, 1) &&
    identical(b, 1) &&
    identical(y, 0) &&
    identical(g, x)
}