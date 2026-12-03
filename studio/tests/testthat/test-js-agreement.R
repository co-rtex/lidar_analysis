# The offline HTML reports compute statistics in JavaScript. The Studio re-implements them in R.
# This test extracts the ORIGINAL functions from lidar_results/*.html, runs them in Node on the
# same inputs, and requires agreement to 1e-12.

extract_js <- function(lines, start_pattern) {
  i <- grep(start_pattern, lines)[1]
  if (is.na(i)) stop("JS function not found: ", start_pattern)
  depth <- 0; out <- character()
  for (j in i:length(lines)) {
    ln <- lines[j]; out <- c(out, ln)
    depth <- depth + lengths(regmatches(ln, gregexpr("\\{", ln))) - lengths(regmatches(ln, gregexpr("\\}", ln)))
    if (depth <= 0 && j > i || (depth == 0 && grepl("\\}\\s*;?\\s*$", ln))) break
  }
  paste(out, collapse = "\n")
}

node <- Sys.which("node")
skip_if(!nzchar(node), "node not available")

wd <- readLines(file.path(REPO_DIR, "lidar_results", "within_day_template.html"), warn = FALSE)
js <- c(
  extract_js(wd, "^const val=\\("),
  extract_js(wd, "^const quantile=\\("),
  extract_js(wd, "^function calc\\(values\\)"),
  extract_js(wd, "^function pairCorrelation\\("),
  extract_js(wd, "^function regression\\(pairs\\)"),
  extract_js(wd, "^function pointBalance\\(rows\\)"))

run_js <- function(body, input) {
  f <- tempfile(fileext = ".js"); inp <- tempfile(fileext = ".json")
  jsonlite::write_json(input, inp, digits = NA, auto_unbox = TRUE, na = "null")
  writeLines(c(js, sprintf("const INPUT=JSON.parse(require('fs').readFileSync(%s,'utf8'));", jsonlite::toJSON(inp, auto_unbox = TRUE)),
               body), f)
  out <- system2(node, f, stdout = TRUE, stderr = TRUE)
  jsonlite::fromJSON(paste(out, collapse = ""))
}
nan_to_na <- function(x) { x[is.nan(x)] <- NA; x }

set.seed(42)
cases <- list(
  normal = rnorm(57, 1, .3), skewed = rexp(40), ties = c(1, 1, 1, 2, 2, 3), tiny = c(0.2, 0.3),
  single = 5, zero_mean = c(-1, 0, 1), with_bad = c(1.5, NA, 2.5, 3, NA, 4.25, 10),
  real = load_experiment(SYN_DIR)$obs$height_m)

test_that("calc() and trait_summary() agree on every case", {
  # JS val() maps null/"" to NaN, so missing values arrive as null.
  res <- run_js("console.log(JSON.stringify(Object.fromEntries(Object.entries(INPUT).map(([k,v])=>[k,calc(v.map(val))]))))",
                lapply(cases, function(x) I(ifelse(is.finite(x), x, NA))))
  for (k in names(cases)) {
    r <- trait_summary(cases[[k]]); j <- res[[k]]
    for (f in c("n", "mean", "median", "sd", "min", "max", "q1", "q3", "cv", "low", "high")) {
      expect_equal(nan_to_na(r[[f]]), if (is.null(j[[f]])) NA_real_ else as.numeric(j[[f]]), tolerance = 1e-12,
                   info = paste(k, f))
    }
  }
})

test_that("pairCorrelation() and regression() agree", {
  set.seed(7)
  sets <- list(lin = { x <- runif(30); list(x = x, y = 3 * x + rnorm(30, sd = .2)) },
               const = list(x = c(1, 1, 1, 1), y = c(1, 2, 3, 4)),
               two = list(x = c(1, 2), y = c(2, 4)),
               withna = list(x = c(1, 2, NA, 4, 5, 6), y = c(2, 4, 5, NA, 9, 13)),
               perfect = list(x = 1:6, y = 2 * (1:6) + 1))
  body <- paste0("const o={};for(const [k,s] of Object.entries(INPUT)){",
                 "const rows=s.x.map((x,i)=>({a:x,b:s.y[i]}));",
                 "const pc=pairCorrelation(rows,'a','b');",
                 "const pairs=rows.map(r=>({x:val(r.a),y:val(r.b)})).filter(p=>Number.isFinite(p.x)&&Number.isFinite(p.y));",
                 "const rg=regression(pairs);o[k]={r:pc.r,n:pc.n,rr:rg.r,slope:rg.slope,intercept:rg.intercept,r2:rg.r2}}",
                 "console.log(JSON.stringify(o))")
  res <- run_js(body, lapply(sets, function(s) list(x = I(s$x), y = I(s$y))))
  num <- function(v) if (is.null(v)) NA_real_ else as.numeric(v)
  for (k in names(sets)) {
    pc <- pair_correlation(sets[[k]]$x, sets[[k]]$y); f <- ols_fit(sets[[k]]$x, sets[[k]]$y)
    expect_equal(nan_to_na(pc$r), num(res[[k]]$r), tolerance = 1e-12, info = k)
    expect_equal(pc$n, res[[k]]$n, info = k)
    expect_equal(nan_to_na(f$slope), num(res[[k]]$slope), tolerance = 1e-12, info = k)
    expect_equal(nan_to_na(f$intercept), num(res[[k]]$intercept), tolerance = 1e-12, info = k)
    expect_equal(nan_to_na(f$r2), num(res[[k]]$r2), tolerance = 1e-12, info = k)
  }
})

test_that("pointBalance() and point_balance() agree on synthetic passes", {
  e <- load_experiment(SYN_DIR); o <- e$obs[e$obs$date == "2026_05_21" & e$obs$.mapped, ]
  passes <- split(o[, c("side", "points")], o$scan_name)
  res <- run_js("console.log(JSON.stringify(Object.fromEntries(Object.entries(INPUT).map(([k,rows])=>[k,pointBalance(rows)]))))",
                lapply(passes, function(p) lapply(seq_len(nrow(p)), function(i) list(side = p$side[i], points = p$points[i]))))
  for (k in names(passes)) {
    b <- point_balance(passes[[k]])
    expect_equal(b$left, res[[k]]$left); expect_equal(b$right, res[[k]]$right)
    expect_equal(b$ratio, as.numeric(res[[k]]$ratio), tolerance = 1e-12); expect_equal(b$smaller, res[[k]]$smaller)
  }
})
