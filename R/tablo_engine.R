# Reads a GEMPACK TABLO (.tab) model and solves it in R.
#
# Written from the TABLO language itself. It covers what GTAP-RD, GTAP
# version 7, GDyn and ORANI-G use: linear equations in percentage changes or changes,
# formulas, updates, conditional sets, sums, IF conditions, and variables in
# levels with equations that add them up. Post-simulation
# (postsim) statements are skipped.
#
# Main functions: tablo_read(), tablo_load(), tablo_closure(), tablo_solve()

# ---- Splitting the file into statements --------------------------------------

STATEMENT_WORDS <- c(
  "equation", "variable", "read", "write", "file", "assertion", "set", "subset",
  "coefficient", "update", "formula", "zerodivide", "postsim", "mapping", "display",
  "formula&equation"
)

tablo_statements <- function(path) {
  text <- readChar(path, file.size(path), useBytes = TRUE)
  text <- tolower(iconv(text, "latin1", "ASCII", sub = " "))
  text <- gsub("(?s)!\\[\\[!.*?!\\]\\]!", " ", text, perl = TRUE)
  text <- gsub("(?s)!.*?!", " ", text, perl = TRUE)
  text <- gsub("(?s)#.*?#", " ", text, perl = TRUE)
  text <- gsub("\\s+", " ", text)
  parts <- trimws(strsplit(text, ";", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]

  word <- sub("^([a-z]+(&[a-z]+)?).*$", "\\1", sub("^formula *& *equation", "formula&equation", parts))
  known <- word %in% STATEMENT_WORDS
  # A statement without a keyword continues the kind of the statement before it
  kind <- word[known][cumsum(known)]
  body <- ifelse(known, trimws(sub("^([a-z]+ *& *)?[a-z]+", "", parts)), parts)

  # Drop everything between postsim (begin) and postsim (end)
  depth <- cumsum((kind == "postsim" & grepl("begin", body)) -
                    (kind == "postsim" & grepl("end", body)))
  keep <- depth == 0 & kind != "postsim"
  Map(function(k, b) list(kind = k, body = b), kind[keep], body[keep], USE.NAMES = FALSE)
}

# ---- Parsing expressions -----------------------------------------------------

tokenize <- function(x) {
  x <- chartr("[]{}", "()()", x)
  pattern <- '"[^"]*"|[0-9]+\\.?[0-9]*(e[-+]?[0-9]+)?|\\.[0-9]+|[a-z_$][a-z0-9_@]*|<=|>=|<>|[-+*/^(),:=<>]'
  regmatches(x, gregexpr(pattern, x, perl = TRUE))[[1]]
}

WORD_OPERATORS <- c(gt = ">", ge = ">=", lt = "<", le = "<=", eq = "=", ne = "<>",
                    ">" = ">", ">=" = ">=", "<" = "<", "<=" = "<=", "=" = "=",
                    "<>" = "<>", "in" = "in")

new_parser <- function(tokens) {
  p <- new.env()
  p$t <- tokens
  p$i <- 1L
  p
}
peek <- function(p, k = 0L) if (p$i + k <= length(p$t)) p$t[p$i + k] else ""
take <- function(p, expected = NULL) {
  tok <- peek(p)
  if (!is.null(expected) && tok != expected) {
    stop("Expected '", expected, "' but found '", tok, "' in: ", paste(p$t, collapse = " "))
  }
  p$i <- p$i + 1L
  tok
}

parse_binary <- function(p, operators, next_level) {
  left <- next_level(p)
  while (peek(p) %in% operators) {
    op <- take(p)
    left <- list(op = op, a = left, b = next_level(p))
  }
  left
}
parse_or <- function(p) parse_binary(p, "or", parse_and)
parse_and <- function(p) parse_binary(p, "and", parse_not)
parse_not <- function(p) {
  if (peek(p) == "not") {
    take(p)
    return(list(op = "not", a = parse_not(p)))
  }
  parse_compare(p)
}
parse_compare <- function(p) {
  left <- parse_add(p)
  if (peek(p) %in% names(WORD_OPERATORS)) {
    op <- WORD_OPERATORS[[take(p)]]
    left <- list(op = "compare", how = op, a = left, b = parse_add(p))
  }
  left
}
parse_add <- function(p) parse_binary(p, c("+", "-"), parse_mul)
parse_mul <- function(p) parse_binary(p, c("*", "/"), parse_unary)
parse_unary <- function(p) {
  if (peek(p) == "-") {
    take(p)
    return(list(op = "neg", a = parse_unary(p)))
  }
  if (peek(p) == "+") take(p)
  parse_power(p)
}
parse_power <- function(p) {
  base <- parse_primary(p)
  if (peek(p) == "^") {
    take(p)
    return(list(op = "^", a = base, b = parse_unary(p)))
  }
  base
}
parse_primary <- function(p) {
  tok <- take(p)
  if (tok == "(") {
    inner <- parse_or(p)
    take(p, ")")
    return(inner)
  }
  if (grepl("^[0-9.]", tok)) return(list(op = "num", value = as.numeric(tok)))
  if (startsWith(tok, '"')) return(list(op = "str", value = gsub('"', "", tok)))
  if (peek(p) != "(") return(list(op = "ref", name = tok, args = list()))

  take(p, "(")
  if (tok == "sum") {
    index <- take(p)
    take(p, ",")
    set <- take(p)
    cond <- NULL
    if (peek(p) == ":") {
      take(p)
      cond <- parse_or(p)
    }
    take(p, ",")
    inner <- parse_or(p)
    take(p, ")")
    return(list(op = "sum", index = index, set = set, cond = cond, a = inner))
  }
  args <- list(parse_or(p))
  while (peek(p) == ",") {
    take(p)
    args[[length(args) + 1]] <- parse_or(p)
  }
  take(p, ")")
  if (tok %in% c("if", "loge", "exp", "abs", "min", "max", "sqrt", "id01")) {
    return(list(op = "call", name = tok, args = args))
  }
  list(op = "ref", name = tok, args = args)
}

QUALIFIERS <- c("change", "percent_change", "linear", "levels", "parameter", "non_parameter",
                "initial", "always", "real", "integer", "default", "explicit", "orig_level",
                "ge", "gt", "le", "lt", "by_elements", "write", "no_split", "ifheaderexists",
                "no_unit", "unit")

# Reads "(all,i,SET:condition)..." and "(qualifier,...)" groups in front of a statement
parse_front <- function(p) {
  all_list <- list()
  qualifiers <- character()
  while (peek(p) == "(") {
    if (peek(p, 1L) == "all" && peek(p, 2L) == ",") {
      take(p); take(p); take(p)
      index <- take(p)
      take(p, ",")
      set <- take(p)
      cond <- NULL
      if (peek(p) == ":") {
        take(p)
        cond <- parse_or(p)
      }
      take(p, ")")
      all_list[[length(all_list) + 1]] <- list(index = index, set = set, cond = cond)
    } else if (!peek(p, 1L) %in% QUALIFIERS || peek(p, 2L) == "(") {
      break  # A bracket that belongs to the expression
    } else {
      take(p)
      while (peek(p) != ")") qualifiers <- c(qualifiers, take(p))
      take(p)
    }
  }
  list(all = all_list, qualifiers = qualifiers)
}

parse_assignment <- function(p) {
  left <- parse_add(p)
  take(p, "=")
  right <- parse_or(p)
  if (p$i <= length(p$t)) stop("Unread text in: ", paste(p$t, collapse = " "))
  list(left = left, right = right)
}

# ---- Reading the model -------------------------------------------------------

#' Read and solve a model written in the TABLO language
#'
#' TABLO is the language of GEMPACK, in which GTAP's models and many others are
#' written. These functions read such a file and solve the model in R. They cover
#' linear equations in percentage changes or changes, formulas, updates,
#' conditional sets, sums, `IF` conditions, and variables in levels with equations
#' that add them up. Statements for after the simulation are skipped.
#'
#' The order is: `tablo_read()` reads the equations, `tablo_load()` adds the data,
#' `tablo_closure()` says which variables are given, and `tablo_solve()` finds the
#' others. `var_index()` gives the positions of a variable in the solution, and
#' `get_result()` its values. `tablo_next_files()` gives the data for the next year of a
#' dynamic model.
#'
#' `tablo_solve()` moves the levels in `m` to the new equilibrium, so load the model
#' again before another experiment.
#' @param path Path of the model file (.tab)
#' @param statements Result of `tablo_read()`
#' @param files Named list of header arrays, one per logical file name in the model.
#'   `HARr::read_har()` reads such files.
#' @param memory Result of `new_memory()`. Pass the same one for every year of a run
#'   to save time.
#' @param m Result of `tablo_load()`
#' @param name Name of a variable
#' @param ... One character vector of elements, or `NULL` for all, per dimension
#' @param exogenous For `tablo_closure()`, names of variables. For `tablo_solve()`, its result.
#' @param swaps List of pairs: `list(out = positions, into = positions)`
#' @param shocks `list(at = positions of the shocked variables, value = shocks)`
#' @param steps Number of steps in each pass. The passes are combined to remove
#'   the approximation error. With Gragg's method, use all even or all odd numbers.
#' @param method Gragg's method or Euler's
#' @param verbose Show each step
#' @param positive `TRUE` moves each level by its growth rate (in logarithms), so
#'   that no level can fall below zero within a step. Both ways approach the same
#'   result as the number of steps grows.
#' @param solution Result of `tablo_solve()`
#' @return
#' * `tablo_read()`: the statements of the model.
#' * `tablo_load()`: an environment with the sets, the data and the equations.
#' * `new_memory()`: an empty environment that keeps work for the next year.
#' * `tablo_closure()` and `var_index()`: positions in the list of variables.
#' * `tablo_solve()`: a list with the solution `x`, an `error` estimate and each pass.
#' * `get_result()`: a number, or a vector or array with names.
#' * `tablo_next_files()`: the files, with the updated values.
#' @references
#' Harrison, W. J., and Pearson, K. R. (1996). Computing Solutions for Large General
#' Equilibrium Models Using GEMPACK. *Computational Economics*, 9(2), 83-127.
#' \doi{10.1007/BF00123638}
#' @name tablo
#' @export
#' @examples
#' # Two markets with a demand and a supply curve
#' file <- tempfile(fileext = ".tab")
#' writeLines(c(
#'   'File GDATA; Set GOODS (food, cars);',
#'   'Coefficient (all,g,GOODS) SALES(g); Read SALES from file GDATA header "SALE";',
#'   'Variable (all,g,GOODS) p(g); Variable (all,g,GOODS) q(g); Variable (all,g,GOODS) tax(g);',
#'   'Update (all,g,GOODS) SALES(g) = p(g) * q(g);',
#'   'Equation DEMAND (all,g,GOODS) q(g) = -0.5 * [p(g) + tax(g)];',
#'   'Equation SUPPLY (all,g,GOODS) q(g) = 2 * p(g);'), file)
#' m <- tablo_load(tablo_read(file), list(GDATA = list(SALE = c(100, 50))))
#' given <- tablo_closure(m, "tax")
#' solution <- tablo_solve(m, given, list(at = var_index(m, "tax", "cars"), value = 10))
#' get_result(m, solution, "q")
#' m$data$sales
tablo_read <- function(path) {
  statements <- list()
  for (s in tablo_statements(path)) {
    if (s$kind %in% c("write", "display", "file", "subset", "mapping", "assertion")) next
    out <- list(kind = s$kind, text = s$body)

    if (s$kind == "zerodivide") {
      out$off <- grepl("\\boff\\b", s$body)
      out$types <- if (grepl("zero_by_zero", s$body) && !grepl("nonzero_by_zero", s$body)) {
        "zero"
      } else if (grepl("nonzero_by_zero", s$body)) "nonzero" else "zero"
      if (!out$off) out$value <- as.numeric(sub(".*default\\s+", "", s$body))
    } else if (s$kind == "read") {
      m <- regmatches(s$body, regexec(
        '^(\\(.*?\\))?\\s*([a-z0-9_@]+) from file ([a-z0-9_]+) header "([^"]+)"', s$body))[[1]]
      if (!length(m)) stop("Cannot read statement: ", s$body)
      out <- c(out, list(optional = grepl("ifheaderexists", m[2]),
                         name = m[3], file = m[4], header = trimws(m[5])))
    } else if (s$kind == "set") {
      out$name <- sub("^([a-z0-9_@]+).*$", "\\1", s$body)
    } else {
      p <- new_parser(tokenize(s$body))
      if (s$kind %in% c("equation", "formula&equation")) {
        while (peek(p) == "(") parse_front(p)
        out$name <- take(p)
      }
      front <- parse_front(p)
      out$all <- front$all
      out$qualifiers <- front$qualifiers
      if (s$kind %in% c("variable", "coefficient")) {
        target <- parse_primary(p)
        out$name <- target$name
        index <- vapply(target$args, function(a) a$name, "")
        sets <- vapply(front$all, function(a) a$set, "")
        names(sets) <- vapply(front$all, function(a) a$index, "")
        out$sets <- unname(sets[index])
      } else {
        out <- c(out, parse_assignment(p))
      }
    }
    statements[[length(statements) + 1]] <- out
  }
  do.call(c, lapply(statements, expand_levels, levels = level_variables(statements)))
}

# ---- Variables and equations in levels ---------------------------------------
#
# TABLO can declare a variable by its level X. GEMPACK then keeps X as data and
# solves for its percentage change p_X, or its change c_X. The same is done here,
# so the rest of the engine only sees coefficients and linear variables.

# Names of the variables declared in levels, with "p_" or "c_" for each
level_variables <- function(statements) {
  found <- Filter(function(s) s$kind == "variable" && "levels" %in% s$qualifiers, statements)
  vapply(stats::setNames(found, vapply(found, `[[`, "", "name")),
         function(s) if ("change" %in% s$qualifiers) "c_" else "p_", "")
}

expand_levels <- function(s, levels) {
  if (s$kind == "variable" && s$name %in% names(levels)) {
    level <- linear <- s
    level$kind <- "coefficient"
    level$qualifiers <- character()
    linear$name <- paste0(levels[[s$name]], s$name)
    linear$qualifiers <- setdiff(s$qualifiers, "levels")
    reference <- function(name) {
      list(op = "ref", name = name, args = lapply(s$all, function(q) list(op = "ref", name = q$index, args = list())))
    }
    update <- list(kind = "update", text = s$text, all = s$all,
                   qualifiers = if (levels[[s$name]] == "c_") "change" else character(),
                   left = reference(s$name), right = reference(linear$name))
    return(list(level, linear, update))
  }
  if (s$kind == "formula&equation") {
    start <- equation <- s
    start$kind <- "formula"
    start$qualifiers <- c(s$qualifiers, "initial")
    equation$kind <- "equation"
    equation$left <- total_change(s$left, levels)
    equation$right <- total_change(s$right, levels)
    return(list(start, equation))
  }
  list(s)
}

# 100 times the change in a sum or difference of variables in levels
total_change <- function(node, levels) {
  if (node$op %in% c("+", "-")) {
    node$a <- total_change(node$a, levels)
    node$b <- total_change(node$b, levels)
    return(node)
  }
  if (node$op == "sum") {
    node$a <- total_change(node$a, levels)
    return(node)
  }
  if (node$op != "ref" || !node$name %in% names(levels)) stop("Cannot make this levels equation linear")
  linear <- node
  linear$name <- paste0(levels[[node$name]], node$name)
  # Where X is zero its percentage change has no meaning, and is set to zero
  size <- if (levels[[node$name]] == "c_") list(op = "num", value = 100) else
    list(op = "call", name = "id01", args = list(node))
  list(op = "*", a = size, b = linear)
}

# ---- Evaluating expressions --------------------------------------------------
#
# Every expression is evaluated for a whole grid of index values at once.
# A grid holds the element number of each index for each row.
#
# The model is solved hundreds of times with the same equations and new data, so
# each expression is prepared once: compile_value() finds the grids and the
# positions in the data, and gives a function of the model that only does the
# arithmetic, or a number when the expression never changes. A condition on the
# data, such as "if trade is above zero", decides which rows a grid holds. Those
# answers are kept as checks, and the expression is prepared again when one of
# them changes. See prepared().

element_ids <- function(m, x) {
  new <- setdiff(x, m$elements)
  if (length(new)) m$elements <- c(m$elements, new)
  match(x, m$elements)
}

# Element numbers of a set. Sets never change once made, so they are kept.
set_ids <- function(m, set) {
  if (is.null(m$ids[[set]])) m$ids[[set]] <- element_ids(m, m$sets[[set]])
  m$ids[[set]]
}

# The value now of something prepared earlier
value_now <- function(v, m) if (is.function(v)) v(m) else v

combine <- function(how, a, b) {
  force(how)
  if (!is.function(a) && !is.function(b)) return(how(a, b))
  if (!is.function(a)) return(function(m) how(a, b(m)))
  if (!is.function(b)) return(function(m) how(a(m), b))
  function(m) how(a(m), b(m))
}

apply_to <- function(how, a) {
  force(how)
  if (is.function(a)) function(m) how(a(m)) else how(a)
}

# Some rows of a value. A single number stands for every row.
pick_rows <- function(v, rows) {
  force(rows)
  apply_to(function(x) if (length(x) == 1L) x else x[rows], v)
}

# The preparation of one statement: the model and the checks found so far
new_plan <- function(m) {
  plan <- new.env()
  plan$m <- m
  plan$checks <- list()
  plan
}

# Which rows meet a condition. One that depends on the data becomes a check.
condition_rows <- function(plan, node, g, zd) {
  value <- compile_value(plan, node, g, zd)
  n <- g$n
  meets <- apply_to(function(x) rep_len(x != 0, n), value)
  now <- value_now(meets, plan$m)
  if (is.function(meets)) plan$checks[[length(plan$checks) + 1]] <- list(value = meets, was = now)
  now
}

make_grid <- function(plan, all_list, zd) {
  g <- list(n = 1L, ix = list())
  for (q in all_list) g <- expand_grid_by(plan, g, q$index, q$set, q$cond, zd)
  g
}

expand_grid_by <- function(plan, g, index, set, cond, zd) {
  m <- plan$m
  members <- m$sets[[set]]
  if (is.null(members)) stop("Unknown set: ", set)
  k <- length(members)
  out <- list(n = g$n * k, ix = lapply(g$ix, function(v) rep(v, each = k)))
  out$ix[[index]] <- rep(set_ids(m, set), g$n)
  out$parent <- rep(seq_len(g$n), each = k)
  if (!is.null(cond)) out <- subset_grid(out, condition_rows(plan, cond, out, zd))
  out
}

subset_grid <- function(g, keep) {
  keep <- which(rep_len(keep, g$n))
  list(n = length(keep), ix = lapply(g$ix, `[`, keep), parent = g$parent[keep], rows = keep)
}

# Position of each grid row in the array of a coefficient or variable
array_position <- function(m, node, g) {
  sets <- m$dims[[node$name]]
  if (length(sets) != length(node$args)) stop("Wrong number of indices for ", node$name)
  pos <- 1L
  stride <- 1L
  for (d in seq_along(sets)) {
    arg <- node$args[[d]]
    id <- if (arg$op == "str") {
      element_ids(m, arg$value)
    } else if (!is.null(g$ix[[arg$name]])) {
      g$ix[[arg$name]]
    } else {
      stop("Unknown index ", arg$name, " in ", node$name)
    }
    where <- match(id, set_ids(m, sets[d]))
    if (anyNA(where)) stop("Element outside set ", sets[d], " in ", node$name)
    pos <- pos + (where - 1L) * stride
    stride <- stride * length(m$sets[[sets[d]]])
  }
  pos
}

divide <- function(a, b, zd) {
  n <- max(length(a), length(b))
  a <- rep_len(a, n)
  b <- rep_len(b, n)
  out <- a / b
  zero <- b == 0
  if (any(zero)) {
    both <- zero & a == 0
    if (is.na(zd[["zero"]]) && any(both)) stop("Zero divided by zero")
    if (is.na(zd[["nonzero"]]) && any(zero & a != 0)) stop("Nonzero number divided by zero")
    out[both] <- zd[["zero"]]
    out[zero & a != 0] <- zd[["nonzero"]]
  }
  out
}

# Values of a coefficient or variable at each row of the grid
compile_lookup <- function(plan, node, g) {
  m <- plan$m
  name <- node$name
  at <- array_position(m, node, g)
  if (name %in% m$variables) return(function(m) m$x[[name]][at])
  if (is.null(m$data[[name]])) stop("No value for ", name)
  if (identical(as.integer(at), seq_along(m$data[[name]]))) return(function(m) m$data[[name]])
  function(m) m$data[[name]][at]
}

compile_sum <- function(plan, node, g, zd) {
  inner <- expand_grid_by(plan, g, node$index, node$set, node$cond, zd)
  groups <- g$n
  if (!inner$n) return(numeric(groups))
  rows <- inner$rows
  size <- length(plan$m$sets[[node$set]])
  value <- compile_value(plan, node$a, inner, zd)
  n <- inner$n
  # The rows of one group follow each other, so they are the columns of a matrix
  apply_to(function(v) {
    v <- rep_len(v, n)
    if (!is.null(rows)) {
      whole <- numeric(size * groups)
      whole[rows] <- v
      v <- whole
    }
    dim(v) <- c(size, groups)
    colSums(v)
  }, value)
}

compile_if <- function(plan, node, g, zd) {
  yes <- condition_rows(plan, node$args[[1]], g, zd)
  n <- g$n
  first <- if (any(yes)) compile_value(plan, node$args[[2]], subset_grid(g, yes), zd) else 0
  second <- if (length(node$args) > 2 && any(!yes)) {
    compile_value(plan, node$args[[3]], subset_grid(g, !yes), zd)
  } else 0
  combine(function(a, b) {
    out <- numeric(n)
    out[yes] <- a
    out[!yes] <- b
    out
  }, first, second)
}

compile_value <- function(plan, node, g, zd) {
  m <- plan$m
  go <- function(x) compile_value(plan, x, g, zd)
  both <- function(how) combine(how, go(node$a), go(node$b))
  switch(node$op,
    num = node$value,
    str = element_ids(m, node$value),
    neg = apply_to(function(a) -a, go(node$a)),
    not = apply_to(function(a) as.numeric(a == 0), go(node$a)),
    "+" = both(`+`),
    "-" = both(`-`),
    "*" = both(`*`),
    "/" = both(function(a, b) divide(a, b, zd)),
    "^" = both(`^`),
    and = both(function(a, b) as.numeric(a != 0 & b != 0)),
    or = both(function(a, b) as.numeric(a != 0 | b != 0)),
    compare = {
      if (node$how == "in") {
        ids <- set_ids(m, node$b$name)
        apply_to(function(a) as.numeric(a %in% ids), go(node$a))
      } else {
        op <- switch(node$how, "=" = `==`, "<>" = `!=`, match.fun(node$how))
        both(function(a, b) as.numeric(op(a, b)))
      }
    },
    ref = {
      if (!length(node$args) && !is.null(g$ix[[node$name]])) return(g$ix[[node$name]])
      compile_lookup(plan, node, g)
    },
    sum = compile_sum(plan, node, g, zd),
    call = {
      if (node$name == "if") return(compile_if(plan, node, g, zd))
      args <- lapply(node$args, go)
      if (node$name %in% c("min", "max")) {
        return(Reduce(function(a, b) combine(if (node$name == "min") pmin else pmax, a, b), args))
      }
      apply_to(switch(node$name, loge = log, exp = exp, abs = abs, sqrt = sqrt,
                      id01 = function(a) ifelse(a == 0, 1, a)), args[[1]])
    },
    stop("Unknown operation: ", node$op)
  )
}

has_variable <- function(m, node) {
  if (!is.list(node)) return(FALSE)
  if (identical(node$op, "ref") && node$name %in% m$variables) return(TRUE)
  children <- c(list(node[["a"]], node[["b"]]), if (node$op == "call") node$args)
  any(vapply(children, function(x) !is.null(x) && has_variable(m, x), NA))
}

# Coefficients of the variables in a linear expression, as a list of terms with
# rows i, columns j and values x. The values may be functions of the model.
linear_terms <- function(plan, node, g, zd, scale = 1) {
  m <- plan$m
  if (!g$n || !has_variable(m, node)) return(NULL)
  go <- function(x, s = scale) linear_terms(plan, x, g, zd, s)
  value <- function(x) compile_value(plan, x, g, zd)
  switch(node$op,
    ref = list(list(i = seq_len(g$n),
                    j = rep_len(m$offset[[node$name]] + array_position(m, node, g), g$n),
                    x = scale)),
    neg = go(node$a, apply_to(function(a) -a, scale)),
    "+" = c(go(node$a), go(node$b)),
    "-" = c(go(node$a), go(node$b, apply_to(function(a) -a, scale))),
    "*" = {
      left <- has_variable(m, node$a)
      if (left && has_variable(m, node$b)) stop("Equation is not linear")
      if (left) go(node$a, combine(`*`, scale, value(node$b)))
      else go(node$b, combine(`*`, scale, value(node$a)))
    },
    "/" = go(node$a, combine(function(a, b) divide(a, b, zd), scale, value(node$b))),
    sum = {
      inner <- expand_grid_by(plan, g, node$index, node$set, node$cond, zd)
      terms <- linear_terms(plan, node$a, inner, zd, pick_rows(scale, inner$parent))
      lapply(terms, function(t) { t$i <- inner$parent[t$i]; t })
    },
    call = {
      if (node$name != "if") stop("Function of a variable: ", node$name)
      yes <- condition_rows(plan, node$args[[1]], g, zd)
      branch <- function(x, keep) {
        if (is.null(x) || !any(keep)) return(NULL)
        sub <- subset_grid(g, keep)
        terms <- linear_terms(plan, x, sub, zd, pick_rows(scale, sub$rows))
        lapply(terms, function(t) { t$i <- sub$rows[t$i]; t })
      }
      c(branch(node$args[[2]], yes),
        branch(if (length(node$args) > 2) node$args[[3]], !yes))
    },
    stop("Cannot take coefficients of: ", node$op)
  )
}

# What prepare(plan, s) gives for a statement. It is kept in m$memory, which
# the runs of all years share, and made again when a condition has changed.
prepared <- function(m, s, prepare) {
  known <- m$memory$statements[[s$id]]
  if (!is.null(known) && all_checks_hold(m, known$checks)) return(known)
  plan <- new_plan(m)
  out <- prepare(plan, s)
  out$checks <- plan$checks
  out$version <- m$memory$versions <- m$memory$versions + 1
  m$memory$statements[[s$id]] <- out
  out
}

all_checks_hold <- function(m, checks) {
  for (check in checks) if (!identical(check$value(m), check$was)) return(FALSE)
  TRUE
}

# What has been worked out for a model and can be used again. Give the same
# memory to tablo_load() for every year of a run.
#' @rdname tablo
#' @export
new_memory <- function() {
  memory <- new.env()
  memory$statements <- list()
  memory$versions <- 0
  memory
}

# ---- Loading data ------------------------------------------------------------

make_set <- function(m, s, files) {
  body <- s$text
  if (grepl("read elements from file", body)) {
    r <- regmatches(body, regexec('file ([a-z0-9_]+) header "([^"]+)"', body))[[1]]
    return(trimws(tolower(as.character(get_header(files, r[2], r[3])))))
  }
  if (grepl("=\\s*\\(all,", body)) {
    p <- new_parser(tokenize(sub("^[^=]*=", "", body)))
    front <- parse_front(p)$all
    g <- make_grid(new_plan(m), front, c(zero = 0, nonzero = NA))
    return(m$elements[g$ix[[1]]])
  }
  if (grepl("=", body)) {
    tokens <- tokenize(sub("^[^=]*=", "", body))
    value <- function(t) if (startsWith(t, '"')) gsub('"', "", t) else m$sets[[t]]
    out <- value(tokens[1])
    for (k in seq(2, length(tokens), by = 2)) {
      other <- value(tokens[k + 1])
      out <- switch(tokens[k], "+" = , union = union(out, other), "-" = setdiff(out, other),
                    intersect = intersect(out, other),
                    stop("Unknown set operation: ", body))
    }
    return(out)
  }
  trimws(strsplit(sub(".*\\((.*)\\).*", "\\1", body), ",")[[1]])
}

get_header <- function(files, file, header) {
  h <- files[[file]]
  h[[match(tolower(trimws(header)), tolower(trimws(names(h))))]]
}

#' @rdname tablo
#' @export
tablo_load <- function(statements, files, memory = new_memory()) {
  names(files) <- tolower(names(files))
  m <- new.env()
  m$memory <- memory
  m$elements <- character()
  m$sets <- list()
  m$ids <- list()
  m$dims <- list()
  m$data <- list()
  m$variables <- character()
  m$change <- character()
  m$offset <- list()
  m$program <- list()
  m$equations <- list()
  m$updates <- list()
  m$nvar <- 0L
  zd <- c(zero = 0, nonzero = NA)
  size <- function(sets) prod(lengths(m$sets[sets]))

  for (k in seq_along(statements)) {
    s <- statements[[k]]
    s$id <- as.character(k)
    switch(s$kind,
      set = m$sets[[s$name]] <- make_set(m, s, files),
      coefficient = {
        m$dims[[s$name]] <- s$sets
        m$data[[s$name]] <- rep(NA_real_, size(s$sets))
      },
      variable = {
        m$dims[[s$name]] <- s$sets
        m$variables <- c(m$variables, s$name)
        if ("change" %in% s$qualifiers) m$change <- c(m$change, s$name)
        m$offset[[s$name]] <- m$nvar
        m$nvar <- m$nvar + size(s$sets)
      },
      zerodivide = zd[[s$types]] <- if (s$off) NA else s$value,
      read = {
        value <- get_header(files, s$file, s$header)
        if (is.null(value)) {
          if (!s$optional) stop("Header not found: ", s$header)
        } else {
          value <- as.numeric(value)
          if (length(value) != length(m$data[[s$name]])) stop("Wrong size: ", s$name)
          m$data[[s$name]] <- value
        }
      },
      formula = {
        s$zd <- zd
        run_formula(m, s)
        if (!"initial" %in% s$qualifiers) m$program[[length(m$program) + 1]] <- s
      },
      equation = {
        s$zd <- zd
        m$equations[[length(m$equations) + 1]] <- s
      },
      update = {
        s$zd <- zd
        m$updates[[length(m$updates) + 1]] <- s
      })
  }
  m
}

run_formula <- function(m, s) {
  code <- tryCatch(prepared(m, s, prepare_formula),
                   error = function(e) stop(conditionMessage(e), " in formula: ", s$text, call. = FALSE))
  if (!code$n) return(invisible())
  value <- tryCatch(value_now(code$value, m),
                    error = function(e) stop(conditionMessage(e), " in formula: ", s$text, call. = FALSE))
  m$data[[s$left$name]][code$at] <- value
}

prepare_formula <- function(plan, s) {
  g <- make_grid(plan, s$all, s$zd)
  if (!g$n) return(list(n = 0L))
  list(n = g$n, at = array_position(plan$m, s$left, g), value = compile_value(plan, s$right, g, s$zd))
}

# ---- Closure -----------------------------------------------------------------

#' @rdname tablo
#' @export
var_index <- function(m, name, ...) {
  picks <- list(...)
  sets <- m$dims[[name]]
  if (!length(sets)) return(m$offset[[name]] + 1L)
  if (!length(picks)) return(m$offset[[name]] + seq_len(prod(lengths(m$sets[sets]))))
  at <- Map(function(s, p) if (is.null(p)) seq_along(m$sets[[s]]) else match(tolower(p), m$sets[[s]]), sets, picks)
  a <- array(seq_len(prod(lengths(m$sets[sets]))), lengths(m$sets[sets]))
  m$offset[[name]] + as.vector(do.call(`[`, c(list(a), unname(at))))
}

#' @rdname tablo
#' @export
tablo_closure <- function(m, exogenous, swaps = list()) {
  ex <- unlist(lapply(tolower(exogenous), function(v) var_index(m, v)))
  for (s in swaps) {
    if (!all(s$out %in% ex)) stop("A swapped variable is not exogenous")
    if (any(s$into %in% ex)) stop("A swapped-in variable is already exogenous")
    ex <- c(setdiff(ex, s$out), s$into)
  }
  sort(ex)
}

# ---- Solving -----------------------------------------------------------------

prepare_equation <- function(plan, s) {
  g <- make_grid(plan, s$all, s$zd)
  if (!g$n) return(list(n = 0L))
  terms <- c(linear_terms(plan, s$left, g, s$zd), linear_terms(plan, s$right, g, s$zd, -1))
  list(n = g$n, i = unlist(lapply(terms, `[[`, "i")), j = unlist(lapply(terms, `[[`, "j")),
       x = lapply(terms, function(t) {
         n <- length(t$i)
         apply_to(function(x) rep_len(x, n), t$x)
       }))
}

# The equations as a matrix A of the endogenous variables, and the right-hand
# side b that the given changes in the exogenous variables make
equation_system <- function(m, endogenous, step) {
  code <- lapply(m$equations, function(s) prepared(m, s, prepare_equation))
  versions <- vapply(code, `[[`, 0, "version")
  layout <- m$memory$layout
  if (is.null(layout) || !identical(layout$versions, versions) || !identical(layout$endogenous, endogenous)) {
    layout <- m$memory$layout <- matrix_layout(code, versions, endogenous, m$nvar)
  }
  x <- unlist(lapply(code, function(e) lapply(e$x, value_now, m)), use.names = FALSE)
  A <- layout$A
  A@x <- x[layout$first]
  if (length(layout$again)) {
    A@x[layout$again_at] <- A@x[layout$again_at] + as.vector(rowsum(x[layout$again], layout$again_group))
  }
  move <- x[layout$outside] * step[layout$outside_j]
  used <- which(move != 0)
  list(A = A, b = -row_sums(layout$outside_i[used], move[used], nrow(A)))
}

# Where each number of the equations goes in the matrix
matrix_layout <- function(code, versions, endogenous, nvar) {
  size <- vapply(code, `[[`, 0L, "n")
  above <- cumsum(c(0L, size))[seq_along(size)]
  i <- unlist(Map(function(e, k) e$i + k, code, above), use.names = FALSE)
  j <- unlist(lapply(code, `[[`, "j"), use.names = FALSE)
  n <- length(endogenous)
  if (sum(size) != n) stop(sum(size), " equations but ", n, " endogenous variables")
  column <- integer(nvar)
  column[endogenous] <- seq_len(n)
  inside <- which(column[j] > 0L)
  inside <- inside[order(column[j[inside]], i[inside])]
  at_i <- i[inside]
  at_j <- column[j[inside]]
  # Terms with the same row and column are added up
  k <- length(inside)
  new <- c(TRUE, at_i[-1] != at_i[-k] | at_j[-1] != at_j[-k])
  slot <- cumsum(new)[!new]
  outside <- which(column[j] == 0L)
  list(versions = versions, endogenous = endogenous,
       A = new("dgCMatrix", i = as.integer(at_i[new] - 1L), p = c(0L, cumsum(tabulate(at_j[new], n))),
               x = numeric(sum(new)), Dim = c(n, n)),
       first = inside[new], again = inside[!new], again_at = unique(slot), again_group = match(slot, unique(slot)),
       outside = outside, outside_i = i[outside], outside_j = j[outside])
}

# Equations with one unknown are solved first, and unknowns that appear in one
# equation are solved last. Only the remaining core needs a matrix factorisation.
# `memory` is an environment that keeps this order and the last factorisation,
# see solve_core().
solve_sparse <- function(A, b, memory = new.env()) {
  n <- nrow(A)
  size <- A
  size@x <- abs(A@x)
  scale <- 1 / pmax(as.vector(size %*% rep(1, n)), 1e-300)
  A@x <- A@x * scale[A@i + 1L]
  b <- b * scale
  used <- A@x != 0
  o <- memory$order
  if (is.null(o) || !identical(o$p, A@p) || !identical(o$i, A@i) || !identical(o$used, used)) {
    o <- memory$order <- solution_order(A, used)
  }
  x <- numeric(n)
  x[o$first$col] <- solve_block(o$first$own, A@x, b[o$first$row])
  if (length(o$core$row)) {
    rest <- b[o$core$row] - as.vector(fill_block(o$core$first, A@x) %*% x[o$first$col])
    x[o$core$col] <- solve_core(fill_block(o$core$own, A@x), rest, memory)
  }
  known <- c(o$first$col, o$core$col)
  rest <- b[o$last$row] - as.vector(fill_block(o$last$known, A@x) %*% x[known])
  x[o$last$col] <- solve_block(o$last$own, A@x, rest)
  # Every equation must hold, including those solved outside the core
  gap <- max(abs(as.vector(A %*% x) - b))
  if (!is.finite(gap) || gap > 1e-6 * max(1, abs(x))) stop("The solution does not satisfy the equations")
  attr(x, "core") <- length(o$core$row)
  attr(x, "gap") <- gap
  x
}

# The order in which to solve the equations. Only the place of the nonzero
# numbers matters, so one order serves until a number becomes zero or stops
# being zero.
solution_order <- function(A, used) {
  n <- nrow(A)
  oi <- (A@i + 1L)[used]
  oj <- rep(seq_len(n), diff(A@p))[used]
  numbered <- sparseMatrix(i = oi, j = oj, x = which(used), dims = c(n, n))
  row_on <- rep(TRUE, n)
  col_on <- rep(TRUE, n)
  first <- last <- list()
  repeat {
    one <- which(tabulate(oi, n)[oi] == 1L)
    one <- one[!duplicated(oj[one])]
    if (length(one)) {
      first[[length(first) + 1]] <- list(row = oi[one], col = oj[one])
    } else {
      one <- which(tabulate(oj, n)[oj] == 1L)
      one <- one[!duplicated(oi[one])]
      if (!length(one)) break
      last[[length(last) + 1]] <- list(row = oi[one], col = oj[one])
    }
    col_on[oj[one]] <- FALSE
    row_on[oi[one]] <- FALSE
    open <- row_on[oi] & col_on[oj]
    oi <- oi[open]
    oj <- oj[open]
  }
  if (sum(row_on) != sum(col_on)) stop("The remaining system is not square")
  joined <- function(parts, what) as.integer(unlist(lapply(parts, `[[`, what)))
  first <- list(row = joined(first, "row"), col = joined(first, "col"))
  core <- list(row = which(row_on), col = which(col_on))
  last <- list(row = joined(rev(last), "row"), col = joined(rev(last), "col"))
  # Both outer parts are lower triangular in this order
  first$own <- triangle(numbered[first$row, first$col, drop = FALSE], "L")
  core$first <- numbered[core$row, first$col, drop = FALSE]
  core$own <- numbered[core$row, core$col, drop = FALSE]
  last$known <- numbered[last$row, c(first$col, core$col), drop = FALSE]
  last$own <- triangle(numbered[last$row, last$col, drop = FALSE], "L")
  list(p = A@p, i = A@i, used = used, first = first, core = core, last = last)
}

triangle <- function(A, side) {
  A <- as(as(A, "generalMatrix"), "CsparseMatrix")
  new("dtCMatrix", i = A@i, p = A@p, x = A@x, Dim = A@Dim, uplo = side, diag = "N")
}

# A block of a numbered matrix holds positions in `x`. This puts the values in.
fill_block <- function(block, x) {
  block@x <- x[block@x]
  block
}

solve_block <- function(block, x, b) solve_triangle(fill_block(block, x), b)

solve_triangle <- function(A, b) if (length(b)) as.vector(solve(A, b)) else numeric()

# Sum of the values in each of n rows
row_sums <- function(row, value, n) {
  as.vector(sparseMatrix(i = row, j = rep(1L, length(row)), x = value, dims = c(n, 1)))
}

# Solves the core. The matrix changes little from one step to the next, so the
# last factorisation still solves it almost exactly, and a few BiCGSTAB rounds
# remove the rest of the error. This is several times faster than a new
# factorisation, which is made when there is none or the rounds do not converge.
# It is also made after 20 uses, once an old one needs many rounds.
solve_core <- function(A, b, memory = new.env()) {
  if (identical(dim(memory$factor$A), dim(A)) && !isTRUE(memory$old)) {
    x <- refine(A, b, memory$factor)
    memory$uses <- memory$uses + 1
    memory$old <- memory$uses > 20 && !is.null(x) && attr(x, "rounds") > 20
    if (!is.null(x)) return(as.vector(x))
  }
  memory$factor <- NULL
  memory$factor <- factor_core(A)
  memory$uses <- 0
  memory$old <- FALSE
  x <- refine(A, b, memory$factor)
  if (is.null(x)) use_factor(memory$factor, b) else as.vector(x)
}

# BiCGSTAB with an earlier factorisation as the preconditioner. Notes how many rounds
# it took. Gives NULL when the error is still too large after `most` rounds. A round
# takes about 1% of the time of a factorisation, so many are worth it.
refine <- function(A, b, f, tolerance = 1e-13, most = 60) {
  times <- function(v) as.vector(A %*% v)
  goal <- tolerance * max(abs(b), 1e-300)
  x <- use_factor(f, b)
  r <- b - times(x)
  shadow <- r
  rho <- alpha <- omega <- 1
  v <- p <- numeric(length(b))
  for (k in seq_len(most)) {
    if (!all(is.finite(r))) return(NULL)
    if (max(abs(r)) <= goal) return(structure(x, rounds = k))
    rho_new <- sum(shadow * r)
    beta <- rho_new / rho * alpha / omega
    rho <- rho_new
    p <- r + beta * (p - omega * v)
    p_hat <- use_factor(f, p)
    v <- times(p_hat)
    alpha <- rho / sum(shadow * v)
    s <- r - alpha * v
    s_hat <- use_factor(f, s)
    t <- times(s_hat)
    omega <- sum(t * s) / max(sum(t * t), 1e-300)
    x <- x + alpha * p_hat + omega * s_hat
    r <- if (k %% 4) s - omega * t else b - times(x)
  }
  if (all(is.finite(r)) && max(abs(b - times(x))) <= 100 * goal) structure(x, rounds = most) else NULL
}

# Eliminates variables in batches, then factorises the few that are left as a
# dense matrix. Each batch takes pivots that add few new numbers and do not
# touch each other, so the batch is solved with one sparse product.
factor_core <- function(A, fill = 300) {
  whole <- A
  # Equations and unknowns that are left, and the pivots taken so far
  rows <- cols <- seq_len(nrow(A))
  pivot_row <- pivot_col <- integer()
  pivots <- numeric()
  lower <- upper <- list()
  repeat {
    n <- nrow(A)
    if (n < 50) break
    t <- as(A, "TsparseMatrix")
    keep <- t@x != 0
    i <- t@i[keep] + 1L
    j <- t@j[keep] + 1L
    size <- abs(t@x[keep])
    largest <- numeric(n)
    o <- order(i, -size)
    first <- o[!duplicated(i[o])]
    largest[i[first]] <- size[first]
    cost <- (tabulate(i, n)[i] - 1) * (tabulate(j, n)[j] - 1)
    # A pivot much smaller than the rest of its row would lose accuracy. With a higher
    # limit, large elasticities leave many more variables for the dense matrix.
    candidates <- which(size >= 0.02 * largest[i] & cost <= fill)
    candidates <- candidates[order(cost[candidates])]

    in_row <- split(j, factor(i, seq_len(n)))
    in_col <- split(i, factor(j, seq_len(n)))
    row_used <- col_used <- logical(n)
    chosen <- logical(length(i))
    for (k in candidates) {
      if (row_used[i[k]] || col_used[j[k]]) next
      chosen[k] <- TRUE
      col_used[in_row[[i[k]]]] <- TRUE
      row_used[in_col[[j[k]]]] <- TRUE
    }
    if (sum(chosen) < max(20, n / 200)) break

    r <- i[chosen]
    c <- j[chosen]
    pivot <- A[cbind(r, c)]
    right <- A[r, -c, drop = FALSE]
    below <- A[-r, c, drop = FALSE] %*% Diagonal(x = 1 / pivot)
    done <- length(pivots)
    entries <- as(as(below, "generalMatrix"), "TsparseMatrix")
    lower[[length(lower) + 1]] <- list(i = rows[-r][entries@i + 1L], j = done + entries@j + 1L, x = entries@x)
    entries <- as(as(right, "generalMatrix"), "TsparseMatrix")
    upper[[length(upper) + 1]] <- list(i = done + entries@i + 1L, j = cols[-c][entries@j + 1L], x = entries@x)
    pivots <- c(pivots, pivot)
    pivot_row <- c(pivot_row, rows[r])
    pivot_col <- c(pivot_col, cols[c])
    A <- A[-r, -c, drop = FALSE] - below %*% right
    rows <- rows[-r]
    cols <- cols[-c]
  }

  # The batches together, as one lower and one upper triangle
  k <- length(pivots)
  n <- nrow(whole)
  joined <- function(parts, what) unlist(lapply(parts, `[[`, what))
  row_place <- order(c(pivot_row, rows))
  col_place <- order(c(pivot_col, cols))
  L <- sparseMatrix(i = c(seq_len(k), row_place[joined(lower, "i")]), j = c(seq_len(k), joined(lower, "j")),
                    x = c(rep(1, k), joined(lower, "x")), dims = c(n, k))
  U <- sparseMatrix(i = c(seq_len(k), joined(upper, "i")), j = c(seq_len(k), col_place[joined(upper, "j")]),
                    x = c(pivots, joined(upper, "x")), dims = c(k, n))
  top <- seq_len(k)
  under <- k + seq_len(n - k)
  dense <- nrow(A) <= 6000
  list(A = whole, rows = c(pivot_row, rows), cols = c(pivot_col, cols), top = top, under = under,
       L = triangle(L[top, top, drop = FALSE], "L"), below = L[under, top, drop = FALSE],
       U = triangle(U[top, top, drop = FALSE], "U"), right = U[top, under, drop = FALSE],
       lu = if (dense) Matrix::lu(as(as.matrix(A), "generalMatrix")) else Matrix::lu(A))
}

use_factor <- function(f, b) {
  b <- b[f$rows]
  top <- solve_triangle(f$L, b[f$top])
  under <- as.vector(solve(f$lu, b[f$under] - as.vector(f$below %*% top)))
  top <- solve_triangle(f$U, top - as.vector(f$right %*% under))
  x <- numeric(length(b))
  x[f$cols] <- c(top, under)
  x
}

is_change <- function(m) {
  out <- logical(m$nvar)
  for (v in m$change) out[var_index(m, v)] <- TRUE
  out
}

put_values <- function(m, x) {
  size <- vapply(m$variables, function(v) prod(lengths(m$sets[m$dims[[v]]])), 0)
  m$x <- Map(function(from, n) x[from + seq_len(n)], m$offset[m$variables], size)
}

# Moves the updated data by one step. `from` is the data the change is added to
# and `times` is the length of the move in steps (2 for Gragg's middle steps).
run_updates <- function(m, from, times, positive = FALSE) {
  new <- m$data
  for (s in m$updates) {
    code <- prepared(m, s, prepare_update)
    if (!code$n) next
    name <- s$left$name
    new[[name]][code$at] <- if (positive && !is.null(code$rate)) {
      from[[name]][code$at] * exp(times * value_now(code$rate, m) / 100)
    } else {
      from[[name]][code$at] + times * value_now(code$change, m)
    }
  }
  m$data <- new
  for (s in m$program) run_formula(m, s)
}

prepare_update <- function(plan, s) {
  g <- make_grid(plan, s$all, s$zd)
  if (!g$n) return(list(n = 0L))
  value <- function(x) compile_value(plan, x, g, s$zd)
  rate <- if ("change" %in% s$qualifiers) NULL else
    if (s$right$op == "*") combine(`+`, value(s$right$a), value(s$right$b)) else value(s$right)
  change <- if (is.null(rate)) value(s$right) else
    combine(function(a, b) a * b / 100, compile_lookup(plan, s$left, g), rate)
  list(n = g$n, at = array_position(plan$m, s$left, g), change = change, rate = rate)
}

# One pass from the old to the new equilibrium in a fixed number of steps
one_pass <- function(m, exogenous, shocks, steps, change, method, verbose, positive = FALSE) {
  endogenous <- setdiff(seq_len(m$nvar), exogenous)
  level <- ifelse(change, 0, 1)
  before <- NULL
  for (k in seq_len(steps)) {
    step <- numeric(m$nvar)
    # The level of each shocked variable moves in equal steps
    step[exogenous] <- ifelse(change[exogenous], shocks / steps,
                              100 * (shocks / steps) / (100 + shocks * (k - 1) / steps))
    system <- equation_system(m, endogenous, step)
    sol <- solve_sparse(system$A, system$b, m$memory)
    m$core <- attr(sol, "core")
    m$gap <- max(m$gap, attr(sol, "gap"))
    step[endogenous] <- sol
    put_values(m, step)

    now <- list(level = level, data = m$data)
    midpoint <- method == "gragg" && k > 1
    from <- if (midpoint) before else now
    times <- if (midpoint) 2 else 1
    level <- if (positive) ifelse(change, from$level + times * step, from$level * exp(times * step / 100)) else
      from$level + times * ifelse(change, step, level * step / 100)
    level[exogenous] <- ifelse(change[exogenous], 0, 1) +
      ifelse(change[exogenous], shocks, shocks / 100) * k / steps
    run_updates(m, from$data, times, positive)
    before <- now
    if (verbose) message("  step ", k, "/", steps)
  }
  ifelse(change, level, (level - 1) * 100)
}

# Richardson extrapolation over passes with different numbers of steps
extrapolate <- function(values, steps, power) {
  h <- (1 / steps)^power
  previous <- values[[length(values)]]
  width <- 1
  while (length(values) > 1) {
    previous <- values[[length(values)]]
    n <- length(values)
    values <- lapply(seq_len(n - 1), function(i) {
      values[[i + 1]] + (values[[i + 1]] - values[[i]]) * h[i + width] / (h[i] - h[i + width])
    })
    width <- width + 1
  }
  list(value = values[[1]], previous = previous)
}

#' @rdname tablo
#' @export
tablo_solve <- function(m, exogenous, shocks, steps = c(2, 4, 6),
                        method = c("gragg", "euler"), verbose = FALSE, positive = FALSE) {
  method <- match.arg(method)
  if (!all(shocks$at %in% exogenous)) stop("A shocked variable is not exogenous")
  if (method == "gragg" && length(unique(steps %% 2)) > 1) {
    stop("Gragg's method needs step counts that are all even or all odd")
  }
  value <- numeric(m$nvar)
  value[shocks$at] <- shocks$value
  change <- is_change(m)
  start <- m$data
  passes <- list()
  data <- list()
  for (n in steps) {
    m$data <- start
    passes[[length(passes) + 1]] <-
      one_pass(m, exogenous, value[exogenous], n, change, method, verbose, positive)
    data[[length(data) + 1]] <- m$data
  }
  power <- if (method == "gragg") 2 else 1
  sol <- extrapolate(passes, steps, power)
  m$data <- lapply(setNames(names(start), names(start)), function(k) {
    extrapolate(lapply(data, `[[`, k), steps, power)$value
  })
  # Totals and shares follow exactly from the updated data
  for (s in m$program) run_formula(m, s)
  list(x = sol$value, error = abs(sol$value - sol$previous), passes = passes)
}

#' @rdname tablo
#' @export
get_result <- function(m, solution, name) {
  sets <- m$dims[[name]]
  v <- solution$x[var_index(m, name)]
  if (!length(sets)) return(v)
  array(v, lengths(m$sets[sets]), dimnames = setNames(m$sets[sets], sets))
}

# ---- Year-by-year runs -------------------------------------------------------

#' @rdname tablo
#' @export
tablo_next_files <- function(m, statements, files) {
  names(files) <- tolower(names(files))
  updated <- vapply(m$updates, function(s) s$left$name, "")
  for (s in statements) {
    if (s$kind == "read" && s$name %in% updated) {
      at <- match(tolower(s$header), tolower(trimws(names(files[[s$file]]))))
      files[[s$file]][[at]][] <- m$data[[s$name]]
    }
  }
  files
}
