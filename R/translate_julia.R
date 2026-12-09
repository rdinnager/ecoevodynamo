## Translate a restricted R growth function into Julia source.
##
## The supported subset is documented in ?eed_model. Arithmetic becomes Julia
## broadcasting (.+ .- .* ./ .^), so R's elementwise semantics with scalar
## recycling carry over; anything outside the subset is an error, naming the
## construct, so a model that translates runs the same on both backends.

#' Translate a growth function to Julia
#'
#' Shows the Julia source the Julia backend generates from a model's growth
#' function. Useful for checking a model before running it with
#' `backend = "julia"`.
#'
#' @param model An [eed_model()] or a growth function.
#' @param name Name of the Julia function.
#' @return A character string of Julia source (invisibly printed with `cat`).
#' @export
eed_translate_julia <- function(model, name = "eed_growth") {
  fn <- if (inherits(model, "eed_model")) model$growth else model
  if (!is.function(fn)) stop("Need an eed_model or a function.", call. = FALSE)
  args <- names(formals(fn))
  body_expr <- body(fn)
  stmts <- if (is.call(body_expr) && identical(body_expr[[1]], as.name("{"))) as.list(body_expr)[-1] else list(body_expr)
  assigned <- setdiff(unique(collect_assigned(body_expr)), args)
  loopvars <- unique(collect_loopvars(body_expr))
  locals <- setdiff(assigned, loopvars)
  lines <- c(sprintf("function %s(%s)", name, paste(vapply(args, jl_name, ""), collapse = ", ")),
             if (length(locals)) paste0("    local ", paste(vapply(locals, jl_name, ""), collapse = ", ")),
             unlist(lapply(stmts, jl_stmt, indent = 1)),
             "end")
  paste(lines, collapse = "\n")
}

jl_reserved <- c("begin", "end", "function", "local", "global", "let", "do", "module", "baremodule",
                 "quote", "macro", "struct", "mutable", "abstract", "type", "primitive", "import",
                 "using", "export", "const", "try", "catch", "finally", "return", "break", "continue",
                 "if", "elseif", "else", "for", "while", "in", "isa", "where", "true", "false",
                 "nothing", "missing", "pi", "im")

jl_name <- function(nm) {
  nm <- gsub(".", "_", nm, fixed = TRUE)
  if (nm %in% jl_reserved) nm <- paste0(nm, "_")
  nm
}

collect_assigned <- function(e) {
  if (!is.call(e)) return(character(0))
  out <- character(0)
  if (as.character(e[[1]])[1] %in% c("<-", "=") && is.name(e[[2]])) out <- as.character(e[[2]])
  if (as.character(e[[1]])[1] %in% c("<-", "=") && is.call(e[[2]]) && is.name(e[[2]][[2]])) {
    out <- c(out, character(0))  # indexed assignment: variable must already exist
  }
  c(out, unlist(lapply(as.list(e)[-1], collect_assigned)))
}

collect_loopvars <- function(e) {
  if (!is.call(e)) return(character(0))
  out <- if (identical(e[[1]], as.name("for"))) as.character(e[[2]]) else character(0)
  c(out, unlist(lapply(as.list(e)[-1], collect_loopvars)))
}

jl_unsupported <- function(what, e) {
  stop("Not supported in a growth function for the Julia backend: ", what, "\n  in: ",
       paste(deparse(e), collapse = " "), call. = FALSE)
}

jl_stmt <- function(e, indent) {
  pad <- strrep("    ", indent)
  if (is.call(e)) {
    head <- as.character(e[[1]])[1]
    if (head == "{") return(unlist(lapply(as.list(e)[-1], jl_stmt, indent = indent)))
    if (head == "for") {
      body <- e[[4]]
      return(c(paste0(pad, "for ", jl_name(as.character(e[[2]])), " in ", jl_range(e[[3]])),
               jl_stmt(body, indent + 1), paste0(pad, "end")))
    }
    if (head == "if") {
      out <- c(paste0(pad, "if ", jl_cond(e[[2]])), jl_stmt(e[[3]], indent + 1))
      if (length(e) == 4) out <- c(out, paste0(pad, "else"), jl_stmt(e[[4]], indent + 1))
      return(c(out, paste0(pad, "end")))
    }
    if (head %in% c("<-", "=")) {
      lhs <- e[[2]]
      if (is.name(lhs)) return(paste0(pad, jl_name(as.character(lhs)), " = ", jl_expr(e[[3]])))
      if (is.call(lhs) && identical(lhs[[1]], as.name("["))) {
        return(paste0(pad, jl_expr(lhs), " = ", jl_expr(e[[3]])))
      }
      jl_unsupported("this kind of assignment", e)
    }
    if (head == "while") jl_unsupported("while loops", e)
    if (head == "return") return(paste0(pad, "return ", jl_expr(e[[2]])))
  }
  paste0(pad, jl_expr(e))
}

jl_range <- function(e) {
  if (is.call(e)) {
    head <- as.character(e[[1]])[1]
    if (head == "seq_len") return(paste0("1:(", jl_expr(e[[2]]), ")"))
    if (head == "seq_along") return(paste0("1:length(", jl_expr(e[[2]]), ")"))
    if (head == ":") return(paste0("(", jl_expr(e[[2]]), "):(", jl_expr(e[[3]]), ")"))
  }
  jl_unsupported("a loop range other than seq_len(), seq_along() or a:b", e)
}

jl_cond <- function(e) {
  if (is.call(e)) {
    head <- as.character(e[[1]])[1]
    if (head %in% c("==", "!=", "<", ">", "<=", ">=")) {
      return(paste0("(", jl_expr(e[[2]]), " ", head, " ", jl_expr(e[[3]]), ")"))
    }
    if (head %in% c("&&", "||")) return(paste0("(", jl_cond(e[[2]]), " ", head, " ", jl_cond(e[[3]]), ")"))
    if (head == "!") return(paste0("!", jl_cond(e[[2]])))
    if (head == "(") return(jl_cond(e[[2]]))
  }
  if (isTRUE(e)) return("true")
  if (isFALSE(e)) return("false")
  jl_expr(e)
}

jl_num <- function(x) {
  if (is.integer(x)) return(as.character(x))
  ## whole numbers become Julia integers so they work as indices and ranges;
  ## mixed Int/Float arithmetic in Julia still gives Float results
  if (is.finite(x) && x == round(x) && abs(x) < 1e15) return(format(x, scientific = FALSE))
  if (is.logical(x)) return(if (x) "true" else "false")
  s <- format(x, digits = 17, scientific = FALSE)
  if (!grepl("[.eE]", s)) s <- paste0(s, ".0")
  s
}

jl_math1 <- c(exp = "exp", log = "log", sqrt = "sqrt", abs = "abs", sin = "sin", cos = "cos",
              tan = "tan", tanh = "tanh", log1p = "log1p", expm1 = "expm1", lgamma = "loggamma")

jl_expr <- function(e) {
  if (is.numeric(e) || is.logical(e)) {
    if (length(e) != 1) jl_unsupported("a non-scalar constant", e)
    return(jl_num(e))
  }
  if (is.name(e)) {
    nm <- as.character(e)
    if (nm == "T") return("true")
    if (nm == "F") return("false")
    if (nm == "pi") return("pi")
    return(jl_name(nm))
  }
  if (!is.call(e)) jl_unsupported("this constant", e)
  head <- as.character(e[[1]])[1]
  a <- as.list(e)[-1]
  if (head == "(") return(paste0("(", jl_expr(a[[1]]), ")"))
  if (head %in% c("+", "-", "*", "/", "^")) {
    if (length(a) == 1) {
      if (head == "-") return(paste0("(.-", jl_expr(a[[1]]), ")"))
      if (head == "+") return(jl_expr(a[[1]]))
    }
    return(paste0("(", jl_expr(a[[1]]), " .", head, " ", jl_expr(a[[2]]), ")"))
  }
  if (head %in% c("==", "!=", "<", ">", "<=", ">=")) {
    ## elementwise comparison; Julia Bools act as 0/1 in arithmetic, as in R
    return(paste0("(", jl_expr(a[[1]]), " .", head, " ", jl_expr(a[[2]]), ")"))
  }
  if (head %in% names(jl_math1)) {
    if (length(a) != 1) jl_unsupported(paste0(head, "() with more than one argument"), e)
    return(paste0(jl_math1[[head]], ".(", jl_expr(a[[1]]), ")"))
  }
  if (head %in% c("sum", "prod")) {
    if (length(a) != 1) jl_unsupported(paste0(head, "() with more than one argument"), e)
    return(paste0(head, "(", jl_expr(a[[1]]), ")"))
  }
  if (head %in% c("pmax", "pmin")) {
    if (length(a) != 2) jl_unsupported(paste0(head, "() with other than two arguments"), e)
    return(paste0(if (head == "pmax") "max" else "min", ".(", jl_expr(a[[1]]), ", ", jl_expr(a[[2]]), ")"))
  }
  if (head == "nrow") return(paste0("size(", jl_expr(a[[1]]), ", 1)"))
  if (head == "ncol") return(paste0("size(", jl_expr(a[[1]]), ", 2)"))
  if (head == "length") return(paste0("length(", jl_expr(a[[1]]), ")"))
  if (head == "seq_len") return(paste0("(1:(", jl_expr(a[[1]]), "))"))
  if (head == ":") return(paste0("((", jl_expr(a[[1]]), "):(", jl_expr(a[[2]]), "))"))
  if (head == "$") {
    if (!is.name(a[[1]]) || !is.name(a[[2]])) jl_unsupported("this use of $", e)
    return(paste0(jl_name(as.character(a[[1]])), ".", jl_name(as.character(a[[2]]))))
  }
  if (head == "[") {
    idx <- vapply(a[-1], function(i) if (identical(i, quote(expr = ))) ":" else jl_expr(i), "")
    return(paste0(jl_expr(a[[1]]), "[", paste(idx, collapse = ", "), "]"))
  }
  if (head == "%*%") return(paste0("(", jl_expr(a[[1]]), " * ", jl_expr(a[[2]]), ")"))
  if (head == "t") return(paste0("permutedims(", jl_expr(a[[1]]), ")"))
  if (head == "c") return(paste0("vcat(", paste(vapply(a, jl_expr, ""), collapse = ", "), ")"))
  jl_unsupported(paste0("the function ", head, "()"), e)
}
