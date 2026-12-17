# SPDX-License-Identifier: GPL-3.0-or-later
#
# A small, safe condition language for scenario files (events, news items,
# end screens and exemplar strategies). Conditions are parsed, never passed
# to eval(), so a scenario file cannot run R code.
#
#   condition  := or
#   or         := and ( ("|" | "||" | "or") and )*
#   and        := unary ( ("&" | "&&" | "and") unary )*
#   unary      := ("!" | "not") unary | primary
#   primary    := "TRUE" | "FALSE" | "(" condition ")" | comparison
#   comparison := variable op number
#   op         := ">" | ">=" | "<" | "<=" | "==" | "!="
#   variable   := letters, digits, "_" and "." (e.g. reported_cases, active.lockdown)
#   number     := e.g. 100, 0.2, -0.2, 1e6, 1_000_000

#' Variables available in scenario conditions
#'
#' @param interventions intervention ids (each adds an `active.<id>` variable).
#' @return Named character vector: variable -> description.
#' @export
rule_variables <- function(interventions = character()) {
  base <- c(
    week            = "reporting interval just finished (1, 2, ...)",
    interval        = "same as week",
    reported_cases  = "cases reported in the interval just finished",
    true_cases      = "true new cases in the interval just finished",
    prevalence      = "people currently infectious (true, not shown to students)",
    deaths          = "cumulative deaths",
    new_deaths      = "deaths in the interval just finished",
    growth          = "relative change in reported cases since the previous interval",
    total_cases     = "cumulative true cases",
    total_cost      = "cumulative cost so far (GBP)"
  )
  if (length(interventions)) {
    extra <- stats::setNames(rep("1 if the intervention is in force, else 0", length(interventions)),
                             paste0("active.", interventions))
    base <- c(base, extra)
  }
  base
}

rule_tokenize <- function(text) {
  pattern <- paste0(
    "\\s+|",
    "(?<num>-?[0-9][0-9_]*(\\.[0-9]+)?([eE][-+]?[0-9]+)?|-?\\.[0-9]+([eE][-+]?[0-9]+)?)|",
    "(?<op>>=|<=|==|!=|>|<|&&|\\|\\||&|\\||!)|",
    "(?<paren>[()])|",
    "(?<word>[A-Za-z_][A-Za-z0-9_.]*)"
  )
  tokens <- list()
  pos <- 1L
  n <- nchar(text)
  while (pos <= n) {
    rest <- substr(text, pos, n)
    m <- regexpr(pattern, rest, perl = TRUE)
    if (m != 1L) {
      stop(sprintf("unexpected character '%s' at position %d", substr(rest, 1, 1), pos), call. = FALSE)
    }
    len <- attr(m, "match.length")
    starts <- attr(m, "capture.start")[1, ]
    kind <- NULL
    for (k in c("num", "op", "paren", "word")) if (starts[[k]] == 1L) { kind <- k; break }
    value <- substr(rest, 1, len)
    if (!is.null(kind)) tokens[[length(tokens) + 1]] <- list(kind = kind, value = value, pos = pos)
    pos <- pos + len
  }
  tokens
}

#' Parse a scenario condition
#'
#' @param text condition, e.g. `"reported_cases > 200 & week >= 4"`.
#' @param variables allowed variable names (see [rule_variables()]).
#' @return A compiled rule (class `uflu_rule`) for [rule_eval()].
#' @export
rule_parse <- function(text, variables = names(rule_variables())) {
  if (is.logical(text) && length(text) == 1 && !is.na(text)) text <- if (text) "TRUE" else "FALSE"
  if (!is.character(text) || length(text) != 1 || is.na(text) || !nzchar(trimws(text))) {
    stop("a condition must be a single non-empty string", call. = FALSE)
  }
  toks <- rule_tokenize(text)
  i <- 1L
  peek <- function() if (i <= length(toks)) toks[[i]] else NULL
  take <- function() { t <- toks[[i]]; i <<- i + 1L; t }
  is_word <- function(t, words) !is.null(t) && t$kind == "word" && tolower(t$value) %in% words
  is_op <- function(t, ops) !is.null(t) && t$kind == "op" && t$value %in% ops
  where <- function(t) if (is.null(t)) "at the end" else sprintf("at '%s' (position %d)", t$value, t$pos)

  parse_or <- function() {
    node <- parse_and()
    while (is_op(peek(), c("|", "||")) || is_word(peek(), "or")) {
      take(); node <- list(type = "or", left = node, right = parse_and())
    }
    node
  }
  parse_and <- function() {
    node <- parse_unary()
    while (is_op(peek(), c("&", "&&")) || is_word(peek(), "and")) {
      take(); node <- list(type = "and", left = node, right = parse_unary())
    }
    node
  }
  parse_unary <- function() {
    if (is_op(peek(), "!") || is_word(peek(), "not")) { take(); return(list(type = "not", arg = parse_unary())) }
    parse_primary()
  }
  parse_primary <- function() {
    t <- peek()
    if (is.null(t)) stop("condition ends too early", call. = FALSE)
    if (t$kind == "paren" && t$value == "(") {
      take(); node <- parse_or()
      t2 <- peek()
      if (is.null(t2) || t2$kind != "paren" || t2$value != ")") stop("missing ')' ", where(t2), call. = FALSE)
      take(); return(node)
    }
    if (is_word(t, c("true", "false"))) { take(); return(list(type = "const", value = tolower(t$value) == "true")) }
    if (t$kind != "word") stop("expected a variable ", where(t), call. = FALSE)
    take()
    if (!t$value %in% variables) {
      stop(sprintf("unknown variable '%s'. Known: %s", t$value, paste(variables, collapse = ", ")), call. = FALSE)
    }
    op <- peek()
    if (!is_op(op, c(">", ">=", "<", "<=", "==", "!="))) {
      stop("expected a comparison (>, >=, <, <=, ==, !=) after '", t$value, "' ", where(op), call. = FALSE)
    }
    take()
    num <- peek()
    if (is.null(num) || num$kind != "num") stop("expected a number ", where(num), call. = FALSE)
    take()
    list(type = "cmp", var = t$value, op = op$value, value = as.numeric(gsub("_", "", num$value)))
  }

  tree <- parse_or()
  if (i <= length(toks)) stop("unexpected ", where(peek()), call. = FALSE)
  structure(list(text = text, tree = tree, vars = unique(rule_vars(tree))), class = "uflu_rule")
}

rule_vars <- function(node) {
  switch(node$type,
         cmp = node$var,
         const = character(),
         not = rule_vars(node$arg),
         c(rule_vars(node$left), rule_vars(node$right)))
}

#' Evaluate a compiled condition
#'
#' @param rule a rule from [rule_parse()].
#' @param values named list or vector of variable values. A comparison with
#'   a missing (`NA`) value is `FALSE` (e.g. `growth` in the first week).
#' @return `TRUE` or `FALSE`.
#' @export
rule_eval <- function(rule, values) {
  stopifnot(inherits(rule, "uflu_rule"))
  ev <- function(node) {
    switch(node$type,
      const = node$value,
      not = !ev(node$arg),
      and = ev(node$left) && ev(node$right),
      or = ev(node$left) || ev(node$right),
      cmp = {
        x <- values[[node$var]]
        if (is.null(x)) stop("no value supplied for '", node$var, "'", call. = FALSE)
        x <- as.numeric(x)
        if (length(x) != 1 || is.na(x)) return(FALSE)
        switch(node$op, ">" = x > node$value, ">=" = x >= node$value, "<" = x < node$value,
               "<=" = x <= node$value, "==" = x == node$value, "!=" = x != node$value)
      })
  }
  isTRUE(ev(rule$tree))
}

#' @export
print.uflu_rule <- function(x, ...) {
  cat("<uflu_rule>", x$text, "\n")
  invisible(x)
}

# ---- text templates --------------------------------------------------------

#' Placeholders available in scenario text
#'
#' @return Named character vector: placeholder -> description.
#' @export
template_placeholders <- function() {
  c(rule_variables()[c("week", "reported_cases", "true_cases", "prevalence", "deaths",
                       "new_deaths", "total_cases", "total_cost")],
    growth_pct = "size of the percentage change in reported cases since the previous interval (always positive: say 'up' or 'down' in the text)",
    horizon = "number of reporting intervals in the game")
}

template_names <- function(text) {
  m <- gregexpr("\\{([A-Za-z_][A-Za-z0-9_]*)\\}", text, perl = TRUE)
  out <- regmatches(text, m)[[1]]
  gsub("[{}]", "", out)
}

#' Fill `{placeholders}` in scenario text
#'
#' Numbers are rounded and given thousands separators; `total_cost` is shown
#' in pounds with a pound sign (e.g. 1.2bn); `growth_pct` as the size of the change, as a
#' whole percentage (the text says whether it is up or down).
#' @param text template text.
#' @param values named list of values.
#' @return The filled-in string.
#' @export
template_fill <- function(text, values) {
  for (nm in unique(template_names(text))) {
    v <- values[[nm]]
    s <- if (is.null(v) || (length(v) == 1 && is.na(v))) "\u2013" else template_format(nm, v)
    text <- gsub(paste0("{", nm, "}"), s, text, fixed = TRUE)
  }
  text
}

template_format <- function(name, v) {
  if (name == "total_cost") return(format_gbp(v))
  if (name == "growth_pct") return(format(round(abs(v)), big.mark = ","))
  format(round(v), big.mark = ",", scientific = FALSE, trim = TRUE)
}

#' Format an amount in pounds
#'
#' @param x amount in GBP.
#' @return Strings with a pound sign, e.g. for 950, 12k, 3.5m and 1.2bn.
#' @export
format_gbp <- function(x) {
  gbp <- "\u00a3"
  vapply(x, function(v) {
    a <- abs(v); sign <- if (v < 0) paste0("-", gbp) else gbp
    if (a >= 1e9) sprintf("%s%.1fbn", sign, a / 1e9)
    else if (a >= 1e6) sprintf("%s%.1fm", sign, a / 1e6)
    else if (a >= 1e3) sprintf("%s%.0fk", sign, a / 1e3)
    else sprintf("%s%.0f", sign, a)
  }, character(1))
}
