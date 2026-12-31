# Μικρογραφίες (thumbnails) των άρθρων για τη λίστα άρθρων και την κοινοποίηση
# σε κοινωνικά δίκτυα (og:image). Χωρίς κείμενο σε κάποια γλώσσα, ώστε η ίδια
# εικόνα να χρησιμεύει και στο el/ και στο en/.
#
# Εκτέλεση από τη ρίζα του αποθετηρίου:   Rscript _scripts/make_thumbnails.R
# Γράφει το thumbnail.png στο el/posts/<slug>/ και στο en/posts/<slug>/.
# Για νέο άρθρο: πρόσθεσε μια συνάρτηση στη λίστα `thumbs` και ξανατρέξε.

set.seed(2026)
col <- c(blue = "#4e79a7", orange = "#f28e2b", red = "#e15759", teal = "#76b7b2",
         green = "#59a14f", yellow = "#edc948", purple = "#b07aa1", grey = "#bab0ac")
ink <- "#33415c"
a <- function(x, al) grDevices::adjustcolor(x, alpha.f = al)

blank <- function(xlim = c(0, 1), ylim = c(0, 1)) {
  plot.new(); plot.window(xlim, ylim, asp = NA)
}
circ <- function(x, y, r, ...) {
  t <- seq(0, 2 * pi, length.out = 200); polygon(x + r * cos(t), y + r * sin(t), ...)
}
ellipse_asp <- function() { u <- par("usr"); p <- par("pin"); ((u[2]-u[1])/p[1]) / ((u[4]-u[3])/p[2]) }
circle <- function(x, y, r, ...) {  # κύκλος που φαίνεται κύκλος, ανεξάρτητα από την αναλογία
  k <- ellipse_asp(); t <- seq(0, 2 * pi, length.out = 200)
  polygon(x + r * k * cos(t), y + r * sin(t), ...)
}
omega <- function() {
  rect(0.03, 0.05, 0.97, 0.95, border = ink, lwd = 3)
  text(0.07, 0.87, expression(Omega), cex = 2.2, col = ink)
}
tree <- function(levels, labels = NULL, cols = col) {
  blank()
  nodes <- list(c(0.06, 0.5))
  for (l in seq_along(levels)) {
    k <- levels[l]; new <- list(); n <- length(nodes) * k
    ys <- seq(0.06, 0.94, length.out = n); x <- 0.06 + l * 0.88 / length(levels)
    j <- 0
    for (p in nodes) for (b in seq_len(k)) {
      j <- j + 1
      segments(p[1], p[2], x, ys[j], col = cols[(b - 1) %% length(cols) + 1], lwd = 4)
      new[[j]] <- c(x, ys[j])
    }
    for (q in nodes) points(q[1], q[2], pch = 19, cex = 2.2, col = ink)
    nodes <- new
  }
  for (q in nodes) points(q[1], q[2], pch = 19, cex = 1.8, col = ink)
  invisible(nodes)
}

thumbs <- list(
  "sample-spaces-events" = function() {
    blank(); omega()
    circle(0.42, 0.5, 0.3, col = a(col["blue"], .45), border = col["blue"], lwd = 3)
    circle(0.62, 0.5, 0.3, col = a(col["orange"], .45), border = col["orange"], lwd = 3)
    text(0.3, 0.5, "A", cex = 2.6, col = ink, font = 3); text(0.74, 0.5, "B", cex = 2.6, col = ink, font = 3)
  },
  "probability-definition" = function() {
    s <- 2:12; p <- (6 - abs(s - 7)) / 36
    barplot(p, col = col["blue"], border = NA, axes = FALSE, names.arg = s, cex.names = 1.6,
            col.axis = ink, space = 0.15)
  },
  "kolmogorov-axioms" = function() {
    blank(); omega()
    cs <- c(col["blue"], col["orange"], col["green"])
    xy <- list(c(0.3, 0.42), c(0.55, 0.6), c(0.78, 0.36))
    for (i in 1:3) {
      circle(xy[[i]][1], xy[[i]][2], 0.17, col = a(cs[i], .5), border = cs[i], lwd = 3)
      text(xy[[i]][1], xy[[i]][2], bquote(italic(A)[.(i)]), cex = 2.2, col = ink)
    }
  },
  "probability-approaches" = function() {
    n <- 400; blank(c(1, n), c(0, 1))
    abline(h = 0.5, lty = 2, lwd = 3, col = ink)
    for (k in 1:5) {
      x <- rbinom(n, 1, 0.5); lines(1:n, cumsum(x) / (1:n), col = col[k], lwd = 4)
    }
  },
  "counting-principle" = function() tree(c(2, 3, 2)),
  "permutations-arrangements" = function() {
    p <- rbind(c(1,2,3), c(1,3,2), c(2,1,3), c(2,3,1), c(3,1,2), c(3,2,1))
    cs <- col[c("blue", "orange", "green")]
    blank(c(0.5, 6.5), c(0.4, 3.6))
    for (i in 1:6) for (j in 1:3) {
      symbols(i, 4 - j, circles = 0.38, inches = FALSE, add = TRUE, bg = cs[p[i, j]], fg = "white", lwd = 3)
    }
  },
  "combinations" = function() {
    n <- 6; blank(c(-n - 1, n + 1), c(-0.6, n + 0.6))
    for (r in 0:n) for (k in 0:r) {
      x <- 2 * k - r; y <- n - r; v <- choose(r, k)
      symbols(x, y, circles = 0.85, inches = FALSE, add = TRUE,
              bg = a(col["blue"], 0.15 + 0.85 * v / choose(n, n/2)), fg = NA)
      text(x, y, v, cex = 1.5, col = if (v / choose(n, n/2) > 0.5) "white" else ink, font = 2)
    }
  },
  "bertrand-paradox" = function() {
    blank(c(-1.1, 1.1), c(-1.1, 1.1))
    k <- ellipse_asp(); t <- seq(0, 2*pi, length.out = 300)
    for (i in 1:45) {
      th <- runif(2, 0, 2*pi); long <- abs(sin((th[1]-th[2])/2)) > sqrt(3)/2
      segments(k*cos(th[1]), sin(th[1]), k*cos(th[2]), sin(th[2]),
               col = if (long) col["blue"] else a(col["orange"], .8), lwd = 2.5)
    }
    lines(k*cos(t), sin(t), lwd = 4, col = ink)
    a3 <- pi/2 + c(0, 2*pi/3, 4*pi/3, 0)
    lines(k*cos(a3), sin(a3), lwd = 3, lty = 2, col = col["red"])
  },
  "foundations-exercises" = function() {
    blank(c(0.4, 6.6), c(0.4, 6.6))
    for (i in 1:6) for (j in 1:6) {
      f <- if (i + j == 7) col["orange"] else if (i == j) col["blue"] else a(col["grey"], .45)
      rect(i - 0.45, j - 0.45, i + 0.45, j + 0.45, col = f, border = NA)
    }
  },
  "conditional-probability" = function() {
    g <- expand.grid(x = 1:14, y = 1:9); inB <- g$x <= 8; inA <- g$y <= 4
    blank(c(0.3, 14.7), c(0.3, 9.7))
    rect(0.45, 0.45, 8.55, 9.55, col = a(col["blue"], .12), border = col["blue"], lwd = 3)
    points(g$x, g$y, pch = 19, cex = 2.3,
           col = ifelse(inA & inB, col["red"], ifelse(inA, a(col["red"], .35), ifelse(inB, col["blue"], col["grey"]))))
  },
  "multiplication-rule" = function() {
    blank()
    br <- function(x0, y0, x1, y1, p, hi) segments(x0, y0, x1, y1, lwd = 2 + 18 * p,
                                                   col = if (hi) col["red"] else a(col["blue"], .45), lend = 1)
    br(0.06, 0.5, 0.48, 0.78, 0.4, TRUE);  br(0.06, 0.5, 0.48, 0.22, 0.6, FALSE)
    br(0.48, 0.78, 0.94, 0.92, 1/3, TRUE); br(0.48, 0.78, 0.94, 0.64, 2/3, FALSE)
    br(0.48, 0.22, 0.94, 0.36, 4/9, FALSE); br(0.48, 0.22, 0.94, 0.08, 5/9, FALSE)
    points(c(0.06, 0.48, 0.48, rep(0.94, 4)), c(0.5, 0.78, 0.22, 0.92, 0.64, 0.36, 0.08),
           pch = 21, cex = 3.2, bg = c(ink, col["red"], col["blue"], col["red"], col["blue"], col["red"], col["blue"]), col = "white", lwd = 2)
  },
  "independence" = function() {
    blank()
    pA <- 0.6; pB <- 0.45
    rect(0.05, 0.05, 0.95, 0.95, border = ink, lwd = 3)
    rect(0.05, 0.05, 0.05 + 0.9 * pA, 0.95, col = a(col["blue"], .35), border = NA)
    rect(0.05, 0.05, 0.95, 0.05 + 0.9 * pB, col = a(col["orange"], .35), border = NA)
    rect(0.05, 0.05, 0.05 + 0.9 * pA, 0.05 + 0.9 * pB, col = a(col["red"], .55), border = ink, lwd = 3)
    text(0.05 + 0.45 * pA, 0.05 + 0.45 * pB, expression(italic(P(A)) %.% italic(P(B))), cex = 1.9, col = "white", font = 2)
  },
  "total-probability" = function() {
    blank(); omega()
    xs <- c(0.03, 0.27, 0.48, 0.72, 0.97); cs <- col[c("blue", "orange", "green", "purple")]
    for (i in 1:4) rect(xs[i], 0.05, xs[i+1], 0.95, col = a(cs[i], .25), border = ink, lwd = 2)
    k <- ellipse_asp(); t <- seq(0, 2*pi, length.out = 200)
    polygon(0.5 + 0.36 * cos(t), 0.48 + 0.24 * sin(t), col = a(col["red"], .5), border = col["red"], lwd = 4)
    for (i in 1:4) text((xs[i] + xs[i+1]) / 2, 0.13, bquote(italic(B)[.(i)]), cex = 2, col = ink)
    text(0.5, 0.48, "A", cex = 2.4, font = 3, col = "white")
  },
  "bayes-theorem" = function() {
    x <- seq(0, 1, length.out = 400); blank(c(0, 1), c(0, 9.5))
    pars <- list(c(1,1), c(3,2), c(8,4), c(22,10), c(60,25))
    for (i in seq_along(pars)) {
      y <- dbeta(x, pars[[i]][1], pars[[i]][2])
      polygon(c(0, x, 1), c(0, y, 0), col = a(col["blue"], 0.08 + 0.12 * i), border = col["blue"], lwd = 2 + i/2)
    }
    abline(h = 0, col = ink, lwd = 3)
  },
  "monty-hall" = function() {
    blank(c(0, 3), c(0, 1.25))
    for (i in 1:3) {
      x0 <- i - 0.85; x1 <- i - 0.15
      if (i == 3) {
        rect(x0, 0.1, x1, 1, col = a(col["grey"], .3), border = ink, lwd = 3)
        polygon(c(x0, x0 + 0.16, x0 + 0.16, x0), c(0.1, 0.02, 1.08, 1), col = col["orange"], border = ink, lwd = 3)
      } else {
        rect(x0, 0.1, x1, 1, col = if (i == 1) col["blue"] else col["green"], border = ink, lwd = 3)
        points(x1 - 0.1, 0.55, pch = 19, cex = 2, col = "white")
        text((x0 + x1)/2, 0.75, if (i == 1) "1/3" else "2/3", col = "white", cex = 2.6, font = 2)
      }
    }
  },
  "sensitivity-specificity" = function() {
    x <- seq(-4, 7, length.out = 500); t0 <- 1.8
    blank(range(x), c(0, 0.45))
    y0 <- dnorm(x, 0, 1); y1 <- dnorm(x, 3, 1.2)
    polygon(c(x[x >= t0], rev(x[x >= t0])), c(y1[x >= t0], rep(0, sum(x >= t0))), col = a(col["green"], .5), border = NA)
    polygon(c(x[x >= t0], rev(x[x >= t0])), c(y0[x >= t0], rep(0, sum(x >= t0))), col = a(col["red"], .6), border = NA)
    lines(x, y0, lwd = 4, col = col["blue"]); lines(x, y1, lwd = 4, col = col["orange"])
    abline(v = t0, lwd = 3, lty = 2, col = ink); abline(h = 0, lwd = 3, col = ink)
  },
  "base-rate-fallacy" = function() {
    g <- expand.grid(x = 1:25, y = 1:12)
    st <- rep(col["grey"], nrow(g)); idx <- sample(nrow(g))
    st[idx[1:4]] <- col["red"]; st[idx[5:22]] <- col["orange"]
    blank(c(0.5, 25.5), c(0.5, 12.5))
    points(g$x, g$y, pch = 19, cex = 2, col = st)
  },
  "roc-auc" = function() {
    blank(c(0, 1), c(0, 1))
    rect(0, 0, 1, 1, border = ink, lwd = 3)
    f <- function(x, g) 1 - (1 - x)^g
    x <- seq(0, 1, length.out = 200)
    polygon(c(x, 1, 0), c(f(x, 6), 0, 0), col = a(col["blue"], .25), border = NA)
    lines(x, f(x, 6), lwd = 5, col = col["blue"]); lines(x, f(x, 2.2), lwd = 5, col = col["orange"])
    abline(0, 1, lty = 2, lwd = 3, col = ink)
  },
  "system-reliability" = function() {
    blank(c(0, 10), c(0, 6))
    box <- function(x, y, c) rect(x - 0.7, y - 0.5, x + 0.7, y + 0.5, col = c, border = ink, lwd = 3)
    segments(0.2, 3, 1.6, 3, lwd = 4, col = ink); box(2.3, 3, col["blue"]); segments(3, 3, 4, 3, lwd = 4, col = ink)
    segments(4, 1.3, 4, 4.7, lwd = 4, col = ink); segments(7, 1.3, 7, 4.7, lwd = 4, col = ink)
    for (y in c(1.3, 3, 4.7)) { segments(4, y, 4.8, y, lwd = 4, col = ink); segments(6.2, y, 7, y, lwd = 4, col = ink); box(5.5, y, col["orange"]) }
    segments(7, 3, 8, 3, lwd = 4, col = ink); box(8.7, 3, col["green"]); segments(9.4, 3, 9.9, 3, lwd = 4, col = ink)
  },
  "conditional-exercises" = function() {
    blank()
    m <- matrix(c(0.35, 0.15, 0.1, 0.4), 2)
    cs <- matrix(c(col["blue"], a(col["blue"], .45), col["orange"], a(col["orange"], .45)), 2)
    w <- colSums(m); x0 <- 0.05
    for (j in 1:2) {
      h <- m[, j] / w[j]; y0 <- 0.05
      for (i in 1:2) {
        rect(x0, y0, x0 + 0.88 * w[j], y0 + 0.9 * h[i], col = cs[i, j], border = "white", lwd = 6)
        y0 <- y0 + 0.9 * h[i]
      }
      x0 <- x0 + 0.88 * w[j] + 0.02
    }
  }
  ,
  "random-variables" = function() {
    blank(c(0, 9), c(0, 6))
    k <- c(3, 2, 2, 1, 2, 1, 1, 0); xv <- 1.6 + 1.9 * k
    for (i in 1:8) segments(i, 4.6, xv[i], 1.35, col = a(col["blue"], .55), lwd = 3)
    for (i in 1:8) rect(i - 0.4, 4.6, i + 0.4, 5.6, col = if (k[i] == 2) col["orange"] else "white", border = ink, lwd = 3)
    segments(0.5, 1, 8.5, 1, lwd = 4, col = ink)
    symbols(1.6 + 1.9 * 0:3, rep(1, 4), circles = rep(0.32, 4), inches = FALSE, add = TRUE,
            bg = c("white", "white", col["orange"], "white"), fg = ink, lwd = 3)
  },
  "probability-mass-function" = function() {
    x <- 0:12; f <- 0.25 * 0.75^x
    blank(c(-0.6, 12.6), c(0, 0.27))
    rect(x - 0.36, 0, x + 0.36, f, col = ifelse(x <= 3, col["orange"], col["blue"]), border = NA)
    segments(-0.6, 0, 12.6, 0, lwd = 3, col = ink)
  },
  "cumulative-distribution-function" = function() {
    x <- 0:3; F <- cumsum(c(1, 3, 3, 1) / 8)
    blank(c(-1, 4), c(-0.05, 1.05))
    segments(-1, 0, 0, 0, lwd = 6, col = col["blue"])
    segments(x, F, c(x[-1], 4), F, lwd = 6, col = col["blue"])
    points(x, c(0, F[-4]), pch = 21, bg = "white", col = col["blue"], cex = 3, lwd = 3)
    points(x, F, pch = 19, col = col["blue"], cex = 3)
    segments(-1, -0.03, 4, -0.03, lwd = 3, col = ink)
    segments(1.5, -0.03, 1.5, F[2], lty = 2, lwd = 3, col = col["orange"])
    points(1.5, F[2], pch = 19, col = col["orange"], cex = 3.2)
  }
)

# συχνότητες 600 ρίψεων ζαριού, με τις έδρες από κάτω
thumbs[["random-experiments"]] <- function() {
  x <- sample(1:6, 600, TRUE); f <- as.numeric(table(factor(x, 1:6))) / 600
  blank(c(0.4, 6.6), c(-0.07, 0.24))
  rect(1:6 - 0.38, 0, 1:6 + 0.38, f, col = col[1:6], border = NA)
  abline(h = 1/6, lty = 2, lwd = 3, col = ink)
  pip <- list(0, c(-1, 1), c(-1, 0, 1), c(-1, -1, 1, 1), c(-1, -1, 0, 1, 1), c(-1, -1, -1, 1, 1, 1))
  piy <- list(0, c(1, -1), c(1, 0, -1), c(1, -1, 1, -1), c(1, -1, 0, 1, -1), c(1, 0, -1, 1, 0, -1))
  for (i in 1:6) {
    rect(i - 0.3, -0.065, i + 0.3, -0.01, border = ink, lwd = 2.5, col = "white")
    points(i + pip[[i]] * 0.16, -0.0375 + piy[[i]] * 0.016, pch = 19, cex = 1.1, col = ink)
  }
}

# σ.π.π. 3x² με χρωματισμένο εμβαδόν κάτω από την καμπύλη
thumbs[["probability-density-function"]] <- function() {
  blank(c(-0.08, 1.12), c(-0.15, 3.1))
  x <- seq(0, 1, length.out = 200)
  xa <- seq(0.5, 0.85, length.out = 100)
  polygon(c(0.5, xa, 0.85), c(0, 3 * xa^2, 0), col = a(col["orange"], 0.75), border = NA)
  lines(x, 3 * x^2, lwd = 7, col = col["blue"])
  segments(-0.08, 0, 0, 0, lwd = 7, col = col["blue"]); segments(1, 0, 1.12, 0, lwd = 7, col = col["blue"])
  segments(-0.08, -0.06, 1.12, -0.06, lwd = 3, col = ink)
}

# τραμπάλα: στήλες σ.μ.π. πάνω σε δοκό που ισορροπεί στο κέντρο βάρους
thumbs[["expected-value"]] <- function() {
  blank(c(-0.6, 6.6), c(-0.16, 0.42))
  p <- c(0.06, 0.2, 0.32, 0.22, 0.12, 0.06, 0.02); x <- 0:6; m <- sum(x * p)
  rect(x - 0.3, 0.02, x + 0.3, 0.02 + p, col = col["blue"], border = NA)
  rect(-0.5, 0, 6.5, 0.02, col = ink, border = NA)
  polygon(c(m, m - 0.35, m + 0.35), c(0, -0.13, -0.13), col = col["orange"], border = NA)
}

# μέσοι όροι ρίψεων ζαριού που συγκλίνουν στο 3,5
thumbs[["law-of-large-numbers"]] <- function() {
  N <- 3000
  blank(c(0, log10(N)), c(2.2, 4.8))
  abline(h = 3.5, lwd = 6, col = col["green"])
  for (k in 1:4) {
    r <- cumsum(sample(1:6, N, TRUE)) / seq_len(N)
    lines(log10(seq_len(N)), pmin(pmax(r, 2.25), 4.75), lwd = 4, col = col[c("blue", "orange", "purple", "teal")][k])
  }
}

# ασύμμετρη σ.μ.π. με επικρατούσα τιμή, διάμεσο και μέση τιμή
thumbs[["mode-median"]] <- function() {
  x <- 0:12; f <- 0.25 * 0.75^x
  blank(c(-0.8, 12.8), c(-0.07, 0.3))
  rect(x - 0.35, 0, x + 0.35, f, col = a(col["blue"], 0.45), border = NA)
  points(0, 0.27, pch = 19, cex = 3.4, col = col["orange"])
  segments(2, 0, 2, 0.28, lwd = 6, lty = 2, col = col["green"])
  polygon(c(3, 2.6, 3.4), c(-0.005, -0.06, -0.06), col = col["blue"], border = NA)
}

# δύο κατανομές με το ίδιο κέντρο και διαφορετική διασπορά
thumbs[["variance"]] <- function() {
  x <- seq(-4, 4, length.out = 300)
  blank(c(-4, 4), c(-0.03, 0.85))
  polygon(x, dnorm(x, 0, 2), col = a(col["orange"], 0.45), border = NA)
  polygon(x, dnorm(x, 0, 0.5), col = a(col["blue"], 0.55), border = NA)
  lines(x, dnorm(x, 0, 2), lwd = 5, col = col["orange"]); lines(x, dnorm(x, 0, 0.5), lwd = 5, col = col["blue"])
  segments(0, 0, 0, 0.83, lwd = 4, col = ink)
}

# μια κατανομή με ουρά δεξιά και η κατοπτρική της
thumbs[["skewness-kurtosis"]] <- function() {
  x <- seq(0, 1, length.out = 300)
  blank(c(0, 1), c(-0.05, 3.1))
  polygon(c(0, x, 1), c(0, dbeta(x, 2, 6), 0), col = a(col["blue"], 0.5), border = NA)
  polygon(c(0, x, 1), c(0, dbeta(x, 6, 2), 0), col = a(col["orange"], 0.5), border = NA)
  lines(x, dbeta(x, 2, 6), lwd = 5, col = col["blue"]); lines(x, dbeta(x, 6, 2), lwd = 5, col = col["orange"])
  segments(0, -0.03, 1, -0.03, lwd = 3, col = ink)
}

# ροπογεννήτρια: η καμπύλη M(t) με την εφαπτομένη της στο (0, 1)
thumbs[["moment-generating-function"]] <- function() {
  t <- seq(-1.6, 0.62, length.out = 300); M <- exp(t) / (2 - exp(t))
  blank(c(-1.6, 0.72), c(-0.1, 3.6))
  abline(v = log(2), lwd = 4, lty = 2, col = col["grey"])
  segments(-0.5, 0, 0.6, 2.2, lwd = 5, col = col["green"])
  lines(t, M, lwd = 8, col = col["blue"])
  points(0, 1, pch = 19, cex = 3.2, col = col["orange"])
}

# πιθανογεννήτρια: οι συντελεστές ενός ζαριού και του αθροίσματος δύο ζαριών
thumbs[["probability-generating-function"]] <- function() {
  n <- 2:12; p2 <- (6 - abs(n - 7)) / 36
  blank(c(0.3, 19.7), c(-0.01, 0.2))
  rect(1:6 - 0.38, 0, 1:6 + 0.38, rep(1/6, 6) * 0.6, col = col["blue"], border = NA)
  rect(n + 6.62, 0, n + 7.38, p2 * 1.1, col = col["orange"], border = NA)
}

# λυμένες ασκήσεις: μια σ.π.π. και η συνάρτηση κατανομής της
thumbs[["rv-exercises"]] <- function() {
  x <- seq(0, 2, length.out = 200)
  blank(c(-0.1, 2.1), c(-0.05, 1.1))
  polygon(c(0, x, 2), c(0, 0.75 * x * (2 - x), 0), col = a(col["blue"], 0.45), border = NA)
  xa <- seq(0.5, 1.5, length.out = 100)
  polygon(c(0.5, xa, 1.5), c(0, 0.75 * xa * (2 - xa), 0), col = a(col["orange"], 0.8), border = NA)
  lines(x, (3 * x^2 - x^3) / 4, lwd = 7, col = col["green"])
}

# κοινή σ.π.π. 10x²y στο τρίγωνο, με τις περιθώριες πάνω και δεξιά
thumbs[["joint-distributions"]] <- function() {
  blank(c(-0.05, 1.45), c(-0.05, 1.45))
  g <- 30; pal <- colorRampPalette(c("white", col["blue"]))(100)
  for (i in 1:g) for (j in 1:g) {
    x <- (i - 0.5) / g; y <- (j - 0.5) / g; v <- if (y <= x) 10 * x^2 * y else 0
    rect((i - 1) / g, (j - 1) / g, i / g, j / g, col = pal[1 + round(99 * v / 10)], border = NA)
  }
  rect(0, 0, 1, 1, border = ink, lwd = 3)
  x <- seq(0, 1, length.out = 200)
  polygon(c(0, x, 1), 1.05 + c(0, 5 * x^4, 0) * 0.075, col = a(col["blue"], 0.7), border = NA)
  fy <- 10 / 3 * x * (1 - x^3)
  polygon(1.05 + c(0, fy, 0) * 0.2, c(0, x, 1), col = a(col["green"], 0.7), border = NA)
}

# ανεξαρτησία: πλέγμα γινομένου (αριστερά) και πλέγμα με εξάρτηση (δεξιά)
thumbs[["independent-random-variables"]] <- function() {
  blank(c(0, 2.1), c(0, 1))
  px <- c(0.3, 0.45, 0.25); py <- c(0.5, 0.2, 0.3); cs <- col[c("blue", "orange", "green")]
  cx <- c(0, cumsum(px)); cy <- c(0, cumsum(py))
  for (i in 1:3) for (j in 1:3)
    rect(0.05 + 0.9 * cx[i], 0.05 + 0.9 * cy[j], 0.05 + 0.9 * cx[i + 1], 0.05 + 0.9 * cy[j + 1],
         col = a(cs[j], 0.75), border = "white", lwd = 5)
  cond <- list(c(0.7, 0.2, 0.1), c(0.3, 0.4, 0.3), c(0.1, 0.2, 0.7))
  for (i in 1:3) { cy <- c(0, cumsum(cond[[i]]))
    for (j in 1:3)
      rect(1.15 + 0.9 * cx[i], 0.05 + 0.9 * cy[j], 1.15 + 0.9 * cx[i + 1], 0.05 + 0.9 * cy[j + 1],
           col = a(cs[j], 0.75), border = "white", lwd = 5) }
}

# δεσμευμένη κατανομή: μια στήλη του πίνακα και η κατανομή της
thumbs[["conditional-expectation"]] <- function() {
  blank(c(0, 2.1), c(0, 1))
  m <- matrix(c(1, 2, 3, 2, 3, 4, 3, 4, 5), 3) / 27
  for (i in 1:3) for (j in 1:3) {
    fill <- if (j == 3) a(col["orange"], 0.25 + 3 * m[i, j]) else a(col["blue"], 0.15 + 3 * m[i, j])
    rect(0.05 + (j - 1) * 0.3, 0.05 + (3 - i) * 0.3, 0.05 + j * 0.3, 0.05 + (4 - i) * 0.3,
         col = fill, border = "white", lwd = 5)
  }
  p <- m[, 3] / sum(m[, 3]); q <- rowSums(m)
  for (k in 1:3) {
    rect(1.05 + (k - 1) * 0.33, 0.05, 1.05 + (k - 1) * 0.33 + 0.13, 0.05 + 1.6 * q[k], col = col["teal"], border = NA)
    rect(1.2 + (k - 1) * 0.33, 0.05, 1.2 + (k - 1) * 0.33 + 0.13, 0.05 + 1.6 * p[k], col = col["orange"], border = NA)
  }
  segments(1.02, 0.05, 2.05, 0.05, lwd = 3, col = ink)
}

# συνδιακύμανση: σημεία σε τεταρτημόρια γύρω από τις μέσες τιμές
thumbs[["covariance"]] <- function() {
  blank(c(-3, 3), c(-3, 3))
  rect(0, 0, 3.2, 3.2, col = a(col["blue"], 0.12), border = NA); rect(-3.2, -3.2, 0, 0, col = a(col["blue"], 0.12), border = NA)
  rect(-3.2, 0, 0, 3.2, col = a(col["orange"], 0.12), border = NA); rect(0, -3.2, 3.2, 0, col = a(col["orange"], 0.12), border = NA)
  x <- rnorm(160); y <- 0.7 * x + sqrt(1 - 0.49) * rnorm(160)
  points(x, y, pch = 19, cex = 1.5, col = ifelse(x * y > 0, col["blue"], col["orange"]))
  abline(h = 0, v = 0, lwd = 3, lty = 2, col = ink)
}

# συσχέτιση: τρία νέφη με ρ = −0,8, 0 και 0,9
thumbs[["correlation-coefficient"]] <- function() {
  blank(c(0, 3.2), c(-2.8, 2.8))
  for (k in 1:3) {
    r <- c(-0.8, 0, 0.9)[k]; x <- rnorm(110); y <- r * x + sqrt(1 - r^2) * rnorm(110)
    x <- pmax(pmin(x, 2.6), -2.6) / 2.6 * 0.45 + (k - 0.5) * 1.07; y <- pmax(pmin(y, 2.6), -2.6)
    points(x, y, pch = 19, cex = 1.2, col = a(col[c("orange", "grey", "blue")[k]], 0.85))
  }
}

# ασκήσεις δύο τ.μ.: πίνακας κοινής σ.μ.π. με τις περιθώριες
thumbs[["joint-exercises"]] <- function() {
  blank(c(0, 4.3), c(0, 3.3))
  m <- matrix(c(0.2, 0.3, 0.1, 0.1, 0.2, 0.1), 2, byrow = TRUE)
  for (i in 1:2) for (j in 1:3)
    rect(j - 0.95, 3.2 - i, j - 0.05, 4.1 - i, col = a(col["blue"], 0.2 + 2.2 * m[i, j]), border = NA)
  for (j in 1:3) rect(j - 0.95, 0.1, j - 0.05, 0.1 + 2.6 * sum(m[, j]) * 0.55, col = col["orange"], border = NA)
  for (i in 1:2) rect(3.2, 3.2 - i, 3.2 + 1.8 * sum(m[i, ]), 4.1 - i, col = col["green"], border = NA)
}

# διωνυμική: τρεις σ.μ.π. B(20, p) για p = 0,2, 0,5, 0,8
thumbs[["binomial-distribution"]] <- function() {
  k <- 0:20; blank(c(-0.5, 20.5), c(0, 0.23))
  cs <- col[c("blue", "orange", "green")]; ps <- c(0.2, 0.5, 0.8)
  for (i in 1:3) rect(k - 0.36, 0, k + 0.36, dbinom(k, 20, ps[i]), col = a(cs[i], 0.6), border = NA)
}

# η διωνυμική στην πράξη: σ.μ.π. B(10, 0,4) με τις τιμές X ≥ 6 τονισμένες
thumbs[["binomial-practice"]] <- function() {
  k <- 0:10; f <- dbinom(k, 10, 0.4); blank(c(-0.6, 10.6), c(0, max(f) * 1.08))
  rect(k - 0.38, 0, k + 0.38, f, col = ifelse(k >= 6, col["orange"], col["blue"]), border = NA)
}

# υπεργεωμετρική: πλέγμα 49 αριθμών του Λόττο με 6 επιλεγμένους
thumbs[["hypergeometric-distribution"]] <- function() {
  blank(c(0, 7.6), c(0, 7.2))
  pick <- c(3, 11, 19, 27, 38, 45); drawn <- c(3, 8, 19, 30, 38, 49)
  for (i in 1:49) {
    x <- (i - 1) %% 7 + 0.6; y <- 7 - (i - 1) %/% 7 - 0.4
    fill <- if (i %in% pick && i %in% drawn) col["green"] else if (i %in% pick) col["blue"] else if (i %in% drawn) col["orange"] else a(col["grey"], 0.35)
    circle(x + 0.15, y - 0.1, 0.36, col = fill, border = NA)
  }
}

# Poisson: σ.μ.π. για λ = 1, 4, 10
thumbs[["poisson-distribution"]] <- function() {
  k <- 0:20; blank(c(-0.5, 20.5), c(0, 0.38))
  cs <- col[c("blue", "orange", "green")]; ls <- c(1, 4, 10)
  for (i in 1:3) rect(k - 0.36, 0, k + 0.36, dpois(k, ls[i]), col = a(cs[i], 0.6), border = NA)
}

# Poisson ως όριο: διωνυμική B(12, 1/3) και Poisson(4) με κουκκίδες
thumbs[["poisson-limit-sum"]] <- function() {
  k <- 0:12; blank(c(-0.6, 12.6), c(0, 0.27))
  rect(k - 0.38, 0, k + 0.38, dbinom(k, 12, 1/3), col = col["blue"], border = NA)
  points(k, dpois(k, 4), pch = 19, cex = 3, col = col["orange"])
}

# γεωμετρική: φθίνουσες ράβδοι και μια σειρά αποτυχιών πριν από την επιτυχία
thumbs[["geometric-distribution"]] <- function() {
  n <- 1:12; blank(c(0.3, 12.7), c(-0.09, 0.3))
  rect(n - 0.38, 0, n + 0.38, 0.7^(n - 1) * 0.3, col = col["blue"], border = NA)
  for (i in 1:5) rect(i - 0.38, -0.08, i + 0.38, -0.02, col = if (i < 5) col["orange"] else col["green"], border = NA)
}

# αρνητική διωνυμική: σ.μ.π. NB(r, 0,4) για r = 1, 3, 6
thumbs[["negative-binomial-distribution"]] <- function() {
  n <- 1:30; blank(c(0.3, 30.7), c(0, 0.42))
  cs <- col[c("blue", "orange", "green")]; rs <- c(1, 3, 6)
  for (i in 1:3) { f <- ifelse(n >= rs[i], dnbinom(pmax(n - rs[i], 0), rs[i], 0.4), 0)
    rect(n - 0.38, 0, n + 0.38, f, col = a(cs[i], 0.6), border = NA) }
}

# σύνοψη διακριτών κατανομών: πέντε μικρές σ.μ.π. δίπλα δίπλα
thumbs[["discrete-distributions-summary"]] <- function() {
  blank(c(0, 5), c(0, 1))
  fs <- list(dbinom(0:8, 8, 0.4), dhyper(0:6, 6, 9, 6), dpois(0:8, 2.5), 0.6^(0:8) * 0.4, dnbinom(0:8, 3, 0.5))
  cs <- col[c("blue", "orange", "green", "teal", "grey")]
  for (j in 1:5) { f <- fs[[j]]; k <- seq_along(f); w <- 0.8 / length(f)
    rect(j - 0.9 + (k - 1) * w, 0.05, j - 0.9 + k * w - 0.01, 0.05 + 0.9 * f / max(f), col = cs[j], border = NA) }
}

# ομοιόμορφη: ορθογώνια πυκνότητα με σκιασμένο υποδιάστημα
thumbs[["uniform-distribution"]] <- function() {
  blank(c(-1, 11), c(0, 0.15))
  rect(0, 0, 10, 0.1, col = a(col["blue"], 0.25), border = col["blue"], lwd = 6)
  rect(3, 0, 6, 0.1, col = col["orange"], border = NA)
  segments(-1, 0, 11, 0, lwd = 4, col = ink)
}

# εκθετική: τρεις πυκνότητες λe^(−λx)
thumbs[["exponential-distribution"]] <- function() {
  x <- seq(0, 5, length.out = 300); blank(c(0, 5), c(0, 2.1))
  cs <- col[c("blue", "orange", "green")]; ls <- c(0.5, 1, 2)
  for (i in 1:3) lines(x, ls[i] * exp(-ls[i] * x), lwd = 10, col = cs[i])
  segments(0, 0, 5, 0, lwd = 4, col = ink)
}

# έλλειψη μνήμης: η ουρά μετά το a είναι αντίγραφο της αρχικής πυκνότητας
thumbs[["memoryless-property"]] <- function() {
  x <- seq(0, 8, length.out = 400); f <- function(x) 0.5 * exp(-0.5 * x)
  blank(c(0, 8), c(0, 0.55))
  xa <- x[x >= 2.5]
  polygon(c(2.5, xa, 8), c(0, f(xa), 0), col = a(col["orange"], 0.6), border = NA)
  lines(x, f(x), lwd = 10, col = col["blue"])
  lines(x + 2.5, f(2.5) / f(0) * f(x), lwd = 6, lty = 2, col = col["green"])
  segments(0, 0, 8, 0, lwd = 4, col = ink)
}

thumbs[["erlang-arrival-times"]] <- function() {
  x <- seq(0, 10, length.out = 400)
  blank(c(0, 10), c(-0.12, 0.42))
  for (k in 1:4) lines(x, dgamma(x, k + 1, 1), lwd = 8, col = col[c("blue", "teal", "green", "orange")[k]])
  segments(0, -0.07, 10, -0.07, lwd = 4, col = ink)
  pts <- c(0.8, 2.1, 2.9, 4.6)
  points(pts, rep(-0.07, 4), pch = 19, cex = c(2.2, 2.2, 2.2, 3.4), col = c(rep(col["blue"], 3), col["orange"]))
  segments(0, 0, 10, 0, lwd = 3, col = ink)
}

thumbs[["exponential-exercises"]] <- function() {
  x <- seq(0, 8, length.out = 400); f <- function(x) 0.5 * exp(-0.5 * x)
  blank(c(0, 8), c(0, 0.55))
  q <- -2 * log(0.2)
  xa <- x[x <= q]
  polygon(c(0, xa, q), c(0, f(xa), 0), col = a(col["blue"], 0.45), border = NA)
  xb <- x[x >= q]
  polygon(c(q, xb, 8), c(0, f(xb), 0), col = a(col["orange"], 0.7), border = NA)
  lines(x, f(x), lwd = 10, col = ink)
  segments(q, 0, q, 0.5, lwd = 5, lty = 2, col = col["red"])
  segments(0, 0, 8, 0, lwd = 4, col = ink)
}

thumbs[["normal-distribution"]] <- function() {
  x <- seq(-3.6, 3.6, length.out = 500)
  blank(c(-3.6, 3.6), c(0, 0.44))
  for (k in 3:1) {
    xs <- x[abs(x) <= k]
    polygon(c(-k, xs, k), c(0, dnorm(xs), 0), col = a(col["blue"], c(0.25, 0.25, 0.3)[k]), border = NA)
  }
  lines(x, dnorm(x), lwd = 10, col = ink)
  segments(0, 0, 0, dnorm(0), lwd = 4, lty = 2, col = col["orange"])
  segments(-3.6, 0, 3.6, 0, lwd = 4, col = ink)
}

thumbs[["normal-computations"]] <- function() {
  blank(c(0, 10), c(0, 1))
  x <- seq(0.3, 9.7, length.out = 400); f <- function(x) 0.85 * exp(-(x - 5)^2 / 2.2)
  xs <- x[x <= 3.6]
  polygon(c(0.3, xs, 3.6), c(0.05, 0.05 + f(xs), 0.05), col = a(col["orange"], 0.8), border = NA)
  lines(x, 0.05 + f(x), lwd = 9, col = ink)
  segments(0.3, 0.05, 9.7, 0.05, lwd = 4, col = ink)
  for (i in 0:3) for (j in 0:2) rect(6.6 + i * 0.75, 0.58 + j * 0.13, 7.3 + i * 0.75, 0.69 + j * 0.13,
    col = if (i == 2 && j == 1) col["orange"] else a(col["blue"], 0.25), border = "white", lwd = 2)
}

thumbs[["normal-approximation"]] <- function() {
  n <- 30; p <- 0.4; k <- 0:n; m <- n * p; s <- sqrt(n * p * (1 - p))
  blank(c(3, 21), c(0, 0.17))
  rect(k - 0.38, 0, k + 0.38, dbinom(k, n, p), col = ifelse(k <= 13, col["orange"], col["grey"]), border = NA)
  x <- seq(3, 21, length.out = 400)
  lines(x, dnorm(x, m, s), lwd = 9, col = col["blue"])
  segments(13.5, 0, 13.5, 0.16, lwd = 5, lty = 2, col = col["red"])
  segments(3, 0, 21, 0, lwd = 4, col = ink)
}

thumbs[["gamma-distribution"]] <- function() {
  x <- seq(0.01, 14, length.out = 500)
  blank(c(0, 14), c(0, 0.47))
  ks <- c(1.5, 2.5, 4, 8); cs <- col[c("blue", "teal", "green", "orange")]
  for (i in seq_along(ks)) {
    y <- dgamma(x, ks[i], 1)
    polygon(c(0, x, 14), c(0, pmin(y, 0.55), 0), col = a(cs[i], 0.18), border = NA)
    lines(x, pmin(y, 0.55), lwd = 8, col = cs[i])
  }
  segments(0, 0, 14, 0, lwd = 4, col = ink)
}

thumbs[["beta-distribution"]] <- function() {
  x <- seq(0.005, 0.995, length.out = 400)
  blank(c(0, 1), c(0, 3.4))
  pars <- list(c(0.5, 0.5), c(2, 2), c(8, 4), c(2, 6))
  cs <- col[c("purple", "teal", "orange", "blue")]
  for (i in seq_along(pars)) lines(x, pmin(dbeta(x, pars[[i]][1], pars[[i]][2]), 3.3), lwd = 8, col = cs[i])
  segments(0, 0, 1, 0, lwd = 4, col = ink); segments(0, 0, 0, 3.3, lwd = 3, col = a(ink, 0.4)); segments(1, 0, 1, 3.3, lwd = 3, col = a(ink, 0.4))
}

thumbs[["functions-of-random-variables"]] <- function() {
  blank(c(-0.3, 2.2), c(-0.35, 4.6))
  x <- seq(0, 2, length.out = 200)
  bx <- seq(0, 1.9, by = 0.1)
  rect(bx + 0.01, -0.3, bx + 0.09, -0.3 + 0.25, col = col["blue"], border = NA)
  by <- seq(0, 3.8, by = 0.2); h <- 0.25 / (2 * sqrt(by + 0.1)) * 1.1
  rect(-0.28, by + 0.02, -0.28 + h, by + 0.18, col = col["orange"], border = NA)
  lines(x, x^2, lwd = 10, col = ink)
  for (x0 in c(0.5, 1, 1.5)) {
    segments(x0, 0, x0, x0^2, lwd = 3, lty = 2, col = a(ink, 0.5))
    segments(x0, x0^2, 0, x0^2, lwd = 3, lty = 2, col = a(ink, 0.5))
  }
  segments(0, 0, 2.1, 0, lwd = 4, col = ink); segments(0, 0, 0, 4.4, lwd = 4, col = ink)
}

thumbs[["inverse-transform-sampling"]] <- function() {
  blank(c(-0.25, 4.2), c(-0.08, 1.05))
  x <- seq(0, 4.2, length.out = 300)
  lines(x, 1 - exp(-x), lwd = 10, col = col["blue"])
  for (u in c(0.2, 0.45, 0.7, 0.88)) {
    x0 <- -log(1 - u)
    arrows(0, u, x0, u, lwd = 4, length = 0.12, col = col["orange"])
    segments(x0, u, x0, 0, lwd = 4, lty = 2, col = col["orange"])
    points(x0, 0, pch = 19, cex = 2.4, col = col["red"])
  }
  segments(0, 0, 4.2, 0, lwd = 4, col = ink); segments(0, 0, 0, 1.02, lwd = 4, col = ink)
}

thumbs[["review-problems-1"]] <- function() {
  blank(c(-0.3, 6.3), c(-0.3, 4.3))
  for (i in 0:6) segments(i, 0, i, 4, lwd = 3, col = a(ink, 0.25))
  for (j in 0:4) segments(0, j, 6, j, lwd = 3, col = a(ink, 0.25))
  path <- rbind(c(0,0), c(1,0), c(1,1), c(2,1), c(3,1), c(3,2), c(4,2), c(4,3), c(5,3), c(6,3), c(6,4))
  lines(path, lwd = 12, col = col["orange"])
  points(4, 2, pch = 19, cex = 4, col = col["blue"])
  points(c(0, 6), c(0, 4), pch = 19, cex = 3, col = ink)
}

thumbs[["review-problems-2"]] <- function() {
  blank(c(-0.5, 12.5), c(0, 0.42))
  k <- 0:12
  rect(k - 0.42, 0, k - 0.14, dbinom(k, 10, 0.3), col = col["blue"], border = NA)
  rect(k - 0.14, 0, k + 0.14, dpois(k, 4), col = col["orange"], border = NA)
  rect(k + 0.14, 0, k + 0.42, ifelse(k >= 1, dgeom(k - 1, 0.35), 0), col = col["green"], border = NA)
  segments(-0.5, 0, 12.5, 0, lwd = 4, col = ink)
}

thumbs[["review-problems-3"]] <- function() {
  set.seed(7); s <- colSums(matrix(runif(39 * 4000, 25 - 2.6, 25 + 2.6), nrow = 39))
  h <- hist(s, breaks = seq(940, 1010, by = 2.5), plot = FALSE)
  blank(c(940, 1010), c(0, max(h$density) * 1.1))
  rect(h$breaks[-length(h$breaks)] + 0.2, 0, h$breaks[-1] - 0.2, h$density, col = a(col["blue"], 0.45), border = NA)
  x <- seq(940, 1010, length.out = 300)
  lines(x, dnorm(x, 975, 1.5 * sqrt(39)), lwd = 9, col = col["blue"])
  segments(1000, 0, 1000, max(h$density) * 1.05, lwd = 6, lty = 2, col = col["red"])
  segments(940, 0, 1010, 0, lwd = 4, col = ink)
}

thumbs[["frequency-tables"]] <- function() {
  ages <- c(21, 43, 50, 25, 55, 30, 28, 40, 31, 51, 18, 47, 52, 34, 47, 32, 27, 41, 35, 54,
            30, 48, 36, 43, 38, 33, 27, 39, 41, 43, 32, 22, 46, 52, 29, 32, 34, 34, 42, 36,
            35, 28, 57, 56, 20, 38, 27, 27, 40, 35)
  br <- seq(16, 60, by = 4)
  h <- hist(ages, breaks = br, right = FALSE, plot = FALSE)
  blank(c(8, 68), c(0, max(h$counts) * 1.15))
  rect(br[-length(br)], 0, br[-1], h$counts, col = a(col["blue"], 0.45), border = "white", lwd = 4)
  lines(c(14, h$mids, 62), c(0, h$counts, 0), lwd = 8, col = col["orange"])
  points(h$mids, h$counts, pch = 19, cex = 2.6, col = col["orange"])
  segments(8, 0, 68, 0, lwd = 4, col = ink)
}

thumbs[["arithmetic-harmonic-geometric-mean"]] <- function() {
  blank(c(0, 10), c(0, 4))
  x <- c(1, 2, 2.5, 3, 4, 9)
  segments(0.3, 1.2, 9.7, 1.2, lwd = 4, col = ink)
  points(x, rep(1.6, length(x)), pch = 19, cex = 4, col = a(ink, 0.55))
  m <- c(length(x) / sum(1 / x), exp(mean(log(x))), mean(x))
  cl <- col[c("orange", "green", "blue")]
  for (i in 1:3) {
    segments(m[i], 1.2, m[i], 2.4 + 0.45 * i, lwd = 7, col = cl[i])
    polygon(m[i] + c(-0.35, 0.35, 0), 2.4 + 0.45 * i + c(0.35, 0.35, -0.1), col = cl[i], border = NA)
  }
}

thumbs[["quartiles-boxplot"]] <- function() {
  blank(c(-0.5, 8), c(0, 4))
  x <- c(0, 0, 0, 1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 3, 3, 3, 4, 7)
  segments(0, 2, 1, 2, lwd = 7, col = ink); segments(2.5, 2, 4, 2, lwd = 7, col = ink)
  segments(c(0, 4), 1.6, c(0, 4), 2.4, lwd = 7, col = ink)
  rect(1, 1.3, 2.5, 2.7, col = a(col["blue"], 0.45), border = ink, lwd = 7)
  segments(2, 1.3, 2, 2.7, lwd = 12, col = ink)
  points(7, 2, cex = 5, lwd = 7, col = col["orange"])
  segments(4.75, 0.9, 4.75, 3.1, lwd = 5, lty = 2, col = col["orange"])
  segments(-0.5, 0.6, 8, 0.6, lwd = 4, col = ink)
}

thumbs[["sample-variance-skewness-kurtosis"]] <- function() {
  x <- seq(0, 8, length.out = 300)
  blank(c(-0.3, 8), c(0, 0.6))
  polygon(c(x, rev(x)), c(dgamma(x, 2, 1.2), rep(0, 300)), col = a(col["blue"], 0.35), border = NA)
  lines(x, dgamma(x, 2, 1.2), lwd = 8, col = col["blue"])
  m <- 2 / 1.2; s <- sqrt(2) / 1.2
  segments(m, 0, m, 0.5, lwd = 7, col = col["orange"])
  arrows(m - s, 0.47, m + s, 0.47, code = 3, length = 0.25, lwd = 6, col = col["orange"])
  segments(-0.3, 0, 8, 0, lwd = 4, col = ink)
}

thumbs[["descriptive-statistics-exercises"]] <- function() {
  blank(c(0, 10), c(0, 6))
  h <- c(1.2, 2.6, 3.8, 3.1, 1.9, 0.9)
  rect(0.6 + 0:5 * 0.8, 3, 1.4 + 0:5 * 0.8, 3 + h * 0.7, col = a(col["blue"], 0.45), border = "white", lwd = 4)
  segments(5.5, 4, 6.4, 4, lwd = 6, col = ink); segments(8.6, 4, 9.5, 4, lwd = 6, col = ink)
  rect(6.4, 3.3, 8.6, 4.7, col = a(col["green"], 0.45), border = ink, lwd = 6)
  segments(7.3, 3.3, 7.3, 4.7, lwd = 10, col = ink)
  for (i in 0:2) { rect(0.6, 0.4 + i * 0.75, 9.4, 0.95 + i * 0.75, col = if (i %% 2) a(ink, 0.08) else "white", border = a(ink, 0.3), lwd = 3)
  }
  points(c(7, 7.8, 8.6), c(0.68, 1.43, 2.18), pch = 15, cex = 3, col = col[c("orange", "blue", "green")])
}

thumbs[["samples-and-statistics"]] <- function() {
  blank(c(0, 20), c(0, 12.5))
  set.seed(4)
  band <- rep(1:4, times = c(2, 3, 4, 3))
  tint <- c(col["orange"], col["blue"], col["green"], "#8a5a9e")
  for (r in 1:12) for (cc in 1:20) {
    on <- runif(1) < 0.12
    rect(cc - 0.9, 12.5 - r, cc - 0.1, 13.3 - r, border = NA,
         col = if (on) tint[band[r]] else a(tint[band[r]], 0.22))
  }
}

thumbs[["chi-square-t-f-distributions"]] <- function() {
  x <- seq(-4.5, 4.5, length.out = 400)
  blank(c(-4.5, 4.5), c(0, 0.42))
  polygon(c(x, rev(x)), c(dt(x, 2), rep(0, 400)), col = a(col["orange"], 0.25), border = NA)
  lines(x, dnorm(x), lwd = 7, lty = 2, col = ink)
  lines(x, dt(x, 2), lwd = 8, col = col["orange"])
  lines(x, dt(x, 6), lwd = 8, col = col["blue"])
  segments(-4.5, 0, 4.5, 0, lwd = 4, col = ink)
}

thumbs[["sampling-distribution-of-the-mean"]] <- function() {
  x <- seq(-3.5, 3.5, length.out = 400)
  blank(c(-3.5, 3.5), c(0, 1.65))
  for (i in 1:3) {
    s <- c(1, 0.5, 0.25)[i]; cl <- col[c("blue", "green", "orange")][i]
    polygon(c(x, rev(x)), c(dnorm(x, 0, s), rep(0, 400)), col = a(cl, 0.25), border = NA)
    lines(x, dnorm(x, 0, s), lwd = 7, col = cl)
  }
  segments(-3.5, 0, 3.5, 0, lwd = 4, col = ink)
}

thumbs[["markov-chebyshev-inequalities"]] <- function() {
  k <- seq(1, 5, length.out = 300)
  blank(c(0.8, 5), c(0, 1.05))
  polygon(c(k, rev(k)), c(1 / k^2, 2 * (1 - pnorm(rev(k)))), col = a(col["orange"], 0.2), border = NA)
  lines(k, 1 / k^2, lwd = 8, col = col["orange"])
  lines(k, 2 * (1 - pnorm(k)), lwd = 8, col = col["blue"])
  segments(0.8, 0, 5, 0, lwd = 4, col = ink); segments(1, 0, 1, 1.05, lwd = 4, col = ink)
}

thumbs[["weak-strong-law-of-large-numbers"]] <- function() {
  set.seed(11); n <- 1:3000
  blank(log(c(1, 3000)), c(0.15, 0.85))
  segments(0, 0.5, log(3000), 0.5, lwd = 5, lty = 2, col = ink)
  cl <- col[c("blue", "orange", "green")]
  for (k in 1:3) lines(log(n), cumsum(rbinom(3000, 1, 0.5)) / n, lwd = 7, col = cl[k])
}

thumbs[["central-limit-theorem"]] <- function() {
  k <- 0:20; p <- dbinom(k, 20, 0.3)
  blank(c(-0.5, 16), c(0, max(p) * 1.15))
  rect(k - 0.45, 0, k + 0.45, p, col = a(col["blue"], 0.45), border = NA)
  x <- seq(-0.5, 16, length.out = 300)
  lines(x, dnorm(x, 6, sqrt(4.2)), lwd = 8, col = col["orange"])
  segments(-0.5, 0, 16, 0, lwd = 4, col = ink)
}

thumbs[["cauchy-heavy-tails"]] <- function() {
  x <- seq(-7, 7, length.out = 400)
  blank(c(-7, 7), c(0, 0.42))
  polygon(c(x, rev(x)), c(dcauchy(x), rep(0, 400)), col = a(col["orange"], 0.3), border = NA)
  lines(x, dnorm(x), lwd = 7, lty = 2, col = ink)
  lines(x, dcauchy(x), lwd = 8, col = col["orange"])
  segments(-7, 0, 7, 0, lwd = 4, col = ink)
}

thumbs[["limit-theorems-inference"]] <- function() {
  set.seed(5); k <- 14
  blank(c(-3, 3), c(0.5, k + 0.5))
  m <- rnorm(k); m[9] <- 2.6
  for (i in 1:k) segments(m[i] - 1.96 * 0.7, i, m[i] + 1.96 * 0.7, i, lwd = 9,
                          col = if (abs(m[i]) > 1.96 * 0.7) col["orange"] else a(col["blue"], 0.8))
  segments(0, 0.3, 0, k + 0.7, lwd = 6, lty = 2, col = ink)
}

thumbs[["simulating-limit-theorems-r"]] <- function() {
  set.seed(3); z <- sort((rowMeans(matrix(rexp(400 * 8), 400)) - 1) * sqrt(8))
  q <- qnorm(ppoints(400))
  blank(c(-3, 3), c(-3, 4))
  segments(-3, -3, 3, 3, lwd = 6, col = col["orange"])
  points(q, z, pch = 19, cex = 1.6, col = a(col["blue"], 0.7))
}

thumbs[["limit-theorems-exercises"]] <- function() {
  x <- seq(-3.5, 3.5, length.out = 300)
  blank(c(-3.5, 3.5), c(0, 0.45))
  xx <- x[x >= 1.3]
  polygon(c(xx, rev(xx)), c(dnorm(xx), rep(0, length(xx))), col = a(col["orange"], 0.6), border = NA)
  lines(x, dnorm(x), lwd = 8, col = col["blue"])
  segments(-3.5, 0, 3.5, 0, lwd = 4, col = ink)
}

thumbs[["statistical-models-parameters"]] <- function() {
  blank(c(0, 12), c(0, 0.36))
  set.seed(4); x <- rexp(60, 0.3)
  h <- hist(x[x < 12], breaks = seq(0, 12, 1.5), plot = FALSE)
  rect(h$breaks[-length(h$breaks)] + 0.08, 0, h$breaks[-1] - 0.08, h$density, col = a(col["teal"], 0.6), border = NA)
  xx <- seq(0, 12, length.out = 200)
  lines(xx, dexp(xx, 0.15), lwd = 5, col = a(col["blue"], 0.35), lty = 2)
  lines(xx, dexp(xx, 0.3), lwd = 8, col = col["red"])
  segments(0, 0, 12, 0, lwd = 4, col = ink)
}

thumbs[["estimators-and-estimates"]] <- function() {
  x <- seq(-1.6, 1.6, length.out = 300)
  blank(c(-1.6, 1.6), c(0, 1.9))
  lines(x, dnorm(x, 0, 0.22), lwd = 8, col = col["blue"])
  lines(x, dnorm(x, 0, 0.42), lwd = 8, col = col["green"])
  lines(x, dnorm(x, 0, 0.75), lwd = 8, col = col["orange"])
  segments(0, 0, 0, 1.85, lwd = 4, lty = 2, col = ink)
  segments(-1.6, 0, 1.6, 0, lwd = 4, col = ink)
}

thumbs[["unbiased-estimators"]] <- function() {
  blank(c(0, 100), c(0, 6))
  set.seed(7); n <- 4; r <- 1:100
  ss <- replicate(100, { x <- rnorm(n, 0, 2); sum((x - mean(x))^2) })
  segments(0, 4, 100, 4, lwd = 4, lty = 2, col = ink)
  segments(0, 3, 100, 3, lwd = 3, lty = 3, col = col["orange"])
  lines(r, cumsum(ss / n) / r, lwd = 8, col = col["orange"])
  lines(r, cumsum(ss / (n - 1)) / r, lwd = 8, col = col["blue"])
  segments(0, 0, 100, 0, lwd = 4, col = ink)
}

thumbs[["consistency-efficiency-bias-variance"]] <- function() {
  d <- seq(2.2, 12, length.out = 300); k <- 4
  v <- 2 * k / d^2; b2 <- (k / d - 1)^2
  blank(c(2.2, 12), c(0, 1.3))
  polygon(c(d, rev(d)), c(v, rep(0, length(d))), col = a(col["blue"], 0.45), border = NA)
  polygon(c(d, rev(d)), c(v + b2, rev(v)), col = a(col["orange"], 0.55), border = NA)
  lines(d, v + b2, lwd = 8, col = ink)
  points(6, 2 * k / 36 + (k / 6 - 1)^2, pch = 19, cex = 4, col = col["green"])
  segments(2.2, 0, 12, 0, lwd = 4, col = ink)
}

thumbs[["point-estimation-in-practice"]] <- function() {
  blank(c(0, 10), c(0, 6))
  est <- c(2.2, 4.1, 3.0, 4.6); se <- c(0.5, 0.9, 0.35, 0.7); x <- c(2, 4, 6, 8)
  cs <- c(col["blue"], col["orange"], col["green"], col["purple"])
  for (i in 1:4) {
    segments(x[i], est[i] - 2 * se[i], x[i], est[i] + 2 * se[i], lwd = 8, col = a(cs[i], 0.6))
    points(x[i], est[i], pch = 19, cex = 5, col = cs[i])
  }
  segments(0.5, 0.3, 9.5, 0.3, lwd = 4, col = ink)
}

thumbs[["method-of-moments"]] <- function() {
  x <- seq(0.01, 16, length.out = 300)
  blank(c(0, 16), c(0, 0.25))
  set.seed(3); y <- rgamma(400, 2, 0.5)
  h <- hist(y[y < 16], breaks = seq(0, 16, 1.6), plot = FALSE)
  rect(h$breaks[-length(h$breaks)] + 0.08, 0, h$breaks[-1] - 0.08, h$density * mean(y < 16), col = a(col["teal"], 0.6), border = NA)
  lines(x, dgamma(x, 2, 0.5), lwd = 8, col = col["green"])
  segments(4, 0, 4, 0.23, lwd = 5, lty = 2, col = col["red"])
  segments(0, 0, 16, 0, lwd = 4, col = ink)
}

thumbs[["maximum-likelihood"]] <- function() {
  p <- seq(0.001, 0.999, length.out = 300); L <- p^7 * (1 - p)^3; L <- L / max(L)
  blank(c(0, 1), c(0, 1.1))
  polygon(c(p, rev(p)), c(L, rep(0, length(p))), col = a(col["blue"], 0.25), border = NA)
  lines(p, L, lwd = 8, col = col["blue"])
  segments(0.7, 0, 0.7, 1, lwd = 5, lty = 2, col = col["green"])
  points(0.7, 1, pch = 19, cex = 4, col = col["red"])
  segments(0, 0, 1, 0, lwd = 4, col = ink)
}

thumbs[["maximum-likelihood-optim"]] <- function() {
  cx <- c(-4.2, -3.6, 0.3, 1.1, 5.4, 6.0, 6.5); tt <- seq(-8, 10, length.out = 400)
  ll <- sapply(tt, function(t) -sum(log(1 + (cx - t)^2)))
  blank(c(-8, 10), range(ll) + c(-0.5, 1.5))
  lines(tt, ll, lwd = 8, col = col["blue"])
  path <- c(-1.5, -1, -0.5, 0, 1.46, 0.203, 0.957, 0.828)
  pl <- sapply(path, function(t) -sum(log(1 + (cx - t)^2)))
  lines(path, pl, lwd = 3, lty = 2, col = col["red"])
  points(path, pl, pch = 19, cex = 2.2, col = col["red"])
  points(5.63, -sum(log(1 + (cx - 5.63)^2)), pch = 19, cex = 4, col = col["green"])
}

thumbs[["confidence-intervals-meaning"]] <- function() {
  set.seed(5); blank(c(42, 58), c(0, 21))
  for (i in 1:20) { m <- mean(rnorm(25, 50, 10)); h <- 1.96 * 2
    ok <- abs(m - 50) < h
    segments(m - h, i, m + h, i, lwd = if (ok) 6 else 9, col = if (ok) col["blue"] else col["red"]) }
  segments(50, 0, 50, 21, lwd = 5, col = ink)
}

thumbs[["confidence-interval-mean-z-or-t"]] <- function() {
  x <- seq(-5, 5, length.out = 400)
  blank(c(-5, 5), c(0, 0.42))
  polygon(c(x, rev(x)), c(dt(x, 3), rep(0, 400)), col = a(col["orange"], 0.25), border = NA)
  lines(x, dnorm(x), lwd = 8, col = col["blue"])
  lines(x, dt(x, 3), lwd = 8, col = col["orange"])
  segments(c(-1.96, 1.96), 0, c(-1.96, 1.96), 0.09, lwd = 5, col = col["blue"])
  segments(c(-3.18, 3.18), 0, c(-3.18, 3.18), 0.06, lwd = 5, col = col["orange"])
  segments(-5, 0, 5, 0, lwd = 4, col = ink)
}

thumbs[["confidence-intervals-variance-proportion"]] <- function() {
  n <- 20; z <- 1.96; ps <- seq(0.01, 0.99, length.out = 300); k <- 0:n
  cov <- function(p, wil) { ph <- k / n
    if (wil) { c0 <- (ph + z^2/(2*n))/(1 + z^2/n); h <- z/(1 + z^2/n)*sqrt(ph*(1-ph)/n + z^2/(4*n^2)) } else { c0 <- ph; h <- z*sqrt(ph*(1-ph)/n) }
    sum(dbinom(k, n, p) * (c0 - h <= p & p <= c0 + h)) }
  blank(c(0, 1), c(0.5, 1.04))
  segments(0, 0.95, 1, 0.95, lwd = 4, lty = 2, col = ink)
  lines(ps, sapply(ps, cov, wil = FALSE), lwd = 5, col = col["orange"])
  lines(ps, sapply(ps, cov, wil = TRUE), lwd = 6, col = col["blue"])
}

thumbs[["sample-size"]] <- function() {
  E <- seq(0.01, 0.08, length.out = 300); n <- 1.96^2 * 0.25 / E^2
  blank(c(0.01, 0.08), c(0, 4))
  polygon(c(E, rev(E)), c(log10(n), rep(0, 300)), col = a(col["teal"], 0.3), border = NA)
  lines(E, log10(n), lwd = 8, col = col["teal"])
  points(0.03, log10(1067.1), pch = 19, cex = 4.5, col = col["red"])
  segments(0.01, 0, 0.08, 0, lwd = 4, col = ink)
}

thumbs[["estimation-exercises"]] <- function() {
  blank(c(0, 10), c(0, 6))
  set.seed(9); m <- c(4.6, 5.3, 4.9, 5.6, 4.4); h <- c(0.9, 1.1, 0.7, 1.2, 0.8)
  for (i in 1:5) { segments(m[i] - h[i], i, m[i] + h[i], i, lwd = 9, col = a(col["blue"], 0.75)); points(m[i], i, pch = 19, cex = 3.2, col = col["orange"]) }
  segments(5, 0.3, 5, 5.7, lwd = 4, lty = 2, col = ink)
  rect(7.4, 1.2, 9.4, 4.8, col = a(col["green"], 0.25), border = NA)
  segments(7.8, 3, 8.3, 2.2, lwd = 9, col = col["green"]); segments(8.3, 2.2, 9.1, 4.1, lwd = 9, col = col["green"])
}

thumbs[["hypothesis-testing-logic"]] <- function() {
  k <- 0:10; pr <- dbinom(k, 10, 0.5)
  blank(c(-0.8, 10.8), c(0, 0.27))
  rej <- k %in% c(0, 1, 9, 10)
  rect(k - 0.38, 0, k + 0.38, pr, col = ifelse(rej, col["red"], a(col["blue"], 0.55)), border = NA)
  rect(8.62, 0, 9.38, pr[10], border = ink, lwd = 5)
  segments(-0.8, 0, 10.8, 0, lwd = 4, col = ink)
}

thumbs[["null-alternative-hypotheses"]] <- function() {
  z <- seq(-4, 4, length.out = 400)
  blank(c(-4, 4), c(0, 0.42))
  rz <- z[z > 1.645]; polygon(c(rz, rev(rz)), c(dnorm(rz), rep(0, length(rz))), col = col["red"], border = NA)
  lz <- z[z < -1.96]; polygon(c(lz, rev(lz)), c(dnorm(lz), rep(0, length(lz))), col = a(col["orange"], 0.7), border = NA)
  lines(z, dnorm(z), lwd = 8, col = ink)
  segments(-4, 0, 4, 0, lwd = 4, col = ink)
}

thumbs[["type-i-ii-errors-power"]] <- function() {
  x <- seq(700, 960, length.out = 400); se <- 25; cr <- 841.1
  blank(c(700, 960), c(0, 0.018))
  b <- x[x <= cr]; polygon(c(b, rev(b)), c(dnorm(b, 850, se), rep(0, length(b))), col = a(col["orange"], 0.55), border = NA)
  r <- x[x >= cr]; polygon(c(r, rev(r)), c(dnorm(r, 800, se), rep(0, length(r))), col = col["red"], border = NA)
  lines(x, dnorm(x, 800, se), lwd = 7, col = col["blue"])
  lines(x, dnorm(x, 850, se), lwd = 7, col = col["green"])
  segments(cr, 0, cr, 0.0175, lwd = 4, lty = 2, col = ink)
  segments(700, 0, 960, 0, lwd = 4, col = ink)
}

thumbs[["test-statistic-recipe"]] <- function() {
  x <- seq(-4.5, 4.5, length.out = 400); t0 <- 1.54; df <- 9
  blank(c(-4.5, 4.5), c(-0.03, 0.42))
  for (side in c(-1, 1)) { r <- x[side * x >= t0]; polygon(c(r, rev(r)), c(dt(r, df), rep(0, length(r))), col = a(col["orange"], 0.8), border = NA) }
  lines(x, dt(x, df), lwd = 7, col = col["blue"])
  cr <- qt(0.975, df)
  segments(c(-4.5, cr), -0.015, c(-cr, 4.5), -0.015, lwd = 9, col = col["red"])
  segments(c(-t0, t0), 0, c(-t0, t0), 0.39, lwd = 4, lty = 2, col = ink)
  segments(-4.5, 0, 4.5, 0, lwd = 4, col = ink)
}

thumbs[["z-test-t-test-mean"]] <- function() {
  x <- c(490, 503, 499, 492, 500, 501, 489, 478, 498, 508)
  blank(c(474, 512), c(0, 1))
  k <- ave(round(x / 1.2), round(x / 1.2), FUN = seq_along)
  points(x, 0.5 + 0.09 * k, pch = 21, cex = 4.2, bg = "#9ecae1", col = col["blue"], lwd = 3)
  ci <- t.test(x)$conf.int
  segments(ci[1], 0.3, ci[2], 0.3, lwd = 16, col = a(col["blue"], 0.6))
  points(mean(x), 0.3, pch = 19, cex = 4, col = col["blue"])
  segments(500, 0.08, 500, 0.95, lwd = 6, lty = 2, col = col["red"])
  segments(474, 0.15, 512, 0.15, lwd = 4, col = ink)
}

thumbs[["proportion-z-tests"]] <- function() {
  p <- c(358 / 958, 267 / 869); pp <- 625 / 1827
  blank(c(0, 4), c(0, 0.5))
  rect(c(0.6, 2.2), 0, c(1.8, 3.4), p, col = c(col["blue"], col["orange"]), border = NA)
  se <- sqrt(p * (1 - p) / c(958, 869))
  segments(c(1.2, 2.8), p - 1.96 * se, c(1.2, 2.8), p + 1.96 * se, lwd = 6, col = ink)
  segments(0.3, pp, 3.7, pp, lwd = 5, lty = 2, col = col["green"])
  segments(0.3, 0, 3.7, 0, lwd = 4, col = ink)
}

thumbs[["variance-tests-chi-square-f"]] <- function() {
  blank(c(0, 4), c(0, 0.75))
  x <- seq(0.01, 4, 0.01); y <- df(x, 9, 15)
  lines(x, y, lwd = 7, col = col["blue"])
  k <- x >= qf(0.95, 9, 15)
  polygon(c(x[k][1], x[k], 4), c(0, y[k], 0), col = col["orange"], border = NA)
  segments(0, 0, 4, 0, lwd = 4, col = ink)
}
thumbs[["two-sample-t-tests"]] <- function() {
  blank(c(-4, 6), c(0, 0.45))
  x <- seq(-4, 6, 0.02)
  polygon(x, dnorm(x), col = a(col["blue"], 0.55), border = col["blue"], lwd = 4)
  polygon(x, dnorm(x, 2), col = a(col["orange"], 0.55), border = col["orange"], lwd = 4)
  segments(c(0, 2), 0, c(0, 2), dnorm(0), lwd = 5, lty = 2, col = ink)
}
thumbs[["p-value"]] <- function() {
  blank(c(-4, 4), c(0, 0.45))
  x <- seq(-4, 4, 0.02); lines(x, dnorm(x), lwd = 7, col = col["blue"])
  for (s in c(-1, 1)) { k <- s * x >= 1.9; polygon(c(x[k][1], x[k], x[k][sum(k)]), c(0, dnorm(x[k]), 0), col = col["orange"], border = NA) }
  text(0, 0.15, "p", cex = 9, font = 3, col = ink)
  segments(-4, 0, 4, 0, lwd = 4, col = ink)
}
thumbs[["p-hacking-multiple-testing"]] <- function() {
  # 20 ανεξάρτητοι έλεγχοι, ένας «σημαντικός»
  g <- expand.grid(x = 1:5, y = 1:4)
  blank(c(0.4, 5.6), c(0.4, 4.6))
  hit <- g$x == 4 & g$y == 3
  points(g$x, g$y, pch = 21, cex = 9, lwd = 4, bg = ifelse(hit, col["orange"], "#9ecae1"), col = ifelse(hit, col["red"], col["blue"]))
}
thumbs[["normality-tests-qq-plot"]] <- function() {
  set.seed(5); q <- qnorm(ppoints(30)); y <- sort(rexp(30)); y <- (y - mean(y)) / sd(y)
  blank(c(-2.4, 2.4), c(-2.4, 3.4))
  abline(0, 1, lwd = 7, col = col["red"])
  points(q, y, pch = 19, cex = 2.6, col = col["blue"])
}
thumbs[["chi-square-goodness-of-fit-independence"]] <- function() {
  o <- c(15, 22, 18, 25, 12, 28)
  blank(c(0.3, 6.7), c(0, 30))
  rect(1:6 - 0.36, 0, 1:6 + 0.36, o, col = ifelse(o > 20, col["orange"], col["blue"]), border = NA)
  segments(0.4, 20, 6.6, 20, lwd = 6, lty = 2, col = ink)
  segments(0.4, 0, 6.6, 0, lwd = 4, col = ink)
}
thumbs[["nonparametric-tests-wilcoxon-mann-whitney"]] <- function() {
  g <- c(2, 2, 2, 1, 2, 1, 2, 1, 1, 1)
  blank(c(0.4, 10.6), c(0, 10.8))
  rect(1:10 - 0.38, 0, 1:10 + 0.38, 1:10, col = col[c("blue", "orange")][g], border = NA)
  segments(0.4, 0, 10.6, 0, lwd = 4, col = ink)
}
thumbs[["tests-and-confidence-intervals"]] <- function() {
  x <- seq(-4, 4, 0.01); p <- 2 * pnorm(-abs(x))
  blank(c(-4, 4), c(-0.08, 1.05))
  k <- abs(x) <= 1.96
  polygon(c(-1.96, x[k], 1.96), c(0, p[k], 0), col = a(col["blue"], 0.35), border = NA)
  lines(x, p, lwd = 7, col = col["blue"])
  segments(-4, 0.05, 4, 0.05, lwd = 4, lty = 2, col = col["red"])
  segments(-1.96, 0, 1.96, 0, lwd = 16, col = col["blue"])
  segments(2.8, 0, 2.8, 0.4, lwd = 6, col = col["orange"]); points(2.8, 0.4, pch = 19, cex = 4, col = col["orange"])
}
thumbs[["one-way-anova"]] <- function() {
  set.seed(3); m <- c(7, 9, 6)
  blank(c(0.4, 3.6), c(4, 11.5))
  segments(0.5, mean(m), 3.5, mean(m), lwd = 5, lty = 2, col = ink)
  for (i in 1:3) {
    points(i + runif(12, -0.22, 0.22), m[i] + scale(rnorm(12)) * 0.8, pch = 19, cex = 2.6, col = a(col[c("blue", "orange", "green")][i], 0.6))
    segments(i - 0.33, m[i], i + 0.33, m[i], lwd = 10, col = col[c("blue", "orange", "green")][i])
  }
}
thumbs[["hypothesis-testing-exercises"]] <- function() {
  x <- seq(-4, 4, 0.02)
  blank(c(-4, 4), c(-0.05, 0.45))
  for (s in c(-1, 1)) { k <- s * x >= 1.96; polygon(c(x[k][1], x[k], x[k][sum(k)]), c(0, dnorm(x[k]), 0), col = col["red"], border = NA) }
  lines(x, dnorm(x), lwd = 7, col = col["blue"]); segments(-4, 0, 4, 0, lwd = 4, col = ink)
  text(0, 0.16, "?", cex = 11, font = 2, col = col["orange"])
}
thumbs[["what-is-regression"]] <- function() {
  x <- c(4, 3, 7, 8, 10); y <- c(7, 6, 8, 7, 9); f <- lm(y ~ x)
  blank(c(2, 11), c(5, 10))
  segments(x, y, x, fitted(f), lwd = 6, col = col["red"])
  abline(f, lwd = 7, col = col["orange"])
  points(x, y, pch = 19, cex = 4.4, col = col["blue"])
}
thumbs[["sample-correlation-coefficient"]] <- function() {
  set.seed(4); x <- rnorm(60); y <- 0.8 * x + 0.6 * rnorm(60)
  blank(c(-2.8, 2.8), c(-2.8, 2.8))
  points(x, y, pch = 19, cex = 2.6, col = a(col["blue"], 0.7))
  text(-1.7, 1.7, "r", cex = 9, font = 3, col = col["orange"])
}
thumbs[["correlation-regression-anscombe-quartet"]] <- function() {
  blank(c(0, 44), c(0, 26))
  for (i in 1:4) {
    dx <- c(0, 23, 0, 23)[i]; dy <- c(13.5, 13.5, 0, 0)[i]
    rect(dx + 0.5, dy + 0.5, dx + 20.5, dy + 12, border = grey(0.75), lwd = 3)
    X <- anscombe[[i]]; Y <- anscombe[[i + 4]]
    segments(dx + 2, dy + (4 * 0.85), dx + 19.5, dy + ((3 + 0.5 * 19.5) * 0.85), lwd = 5, col = col["orange"])
    points(dx + X, dy + 0.85 * Y, pch = 19, cex = 1.9, col = col["blue"])
  }
}
thumbs[["least-squares-normal-equations"]] <- function() {
  al <- seq(-9, 9, length.out = 121); be <- seq(-1, 8, length.out = 121)
  S <- outer(al, be, function(p, q) (3 - p - q)^2 + (5 - p - 2 * q)^2 + (10 - p - 3 * q)^2)
  blank(c(-9, 9), c(-1, 8))
  .filled.contour(al, be, S, c(0, 2.5, 5, 12, 25, 50, 100, 200, 400, 1e4), hcl.colors(9, "Blues"))
  lines(6 - 2 * be, be, lwd = 6, col = col["orange"])
  lines((43 - 14 * be) / 6, be, lwd = 6, col = col["green"])
  points(-1, 3.5, pch = 21, cex = 5, bg = col["red"], col = "white", lwd = 4)
}
thumbs[["simple-linear-regression-r"]] <- function() {
  x <- c(4, 4, 7, 8, 8, 2, 9, 10, 5, 3); y <- c(7, 6, 9, 10, 7, 5, 8, 9, 4, 5)
  f <- lm(y ~ x); g <- seq(1, 11, 0.1)
  p <- predict(f, data.frame(x = g), interval = "confidence")
  blank(c(1, 11), c(3, 11))
  polygon(c(g, rev(g)), c(p[, 2], rev(p[, 3])), col = a(col["orange"], 0.25), border = NA)
  lines(g, p[, 1], lwd = 7, col = col["orange"])
  points(x, y, pch = 19, cex = 4, col = col["blue"])
}
thumbs[["r-squared-residuals"]] <- function() {
  set.seed(12); x <- seq(0.5, 10, length.out = 46); y <- rnorm(46, 0, 0.08 + 0.17 * x)
  blank(c(0, 10.5), c(-4.6, 4.6))
  polygon(c(0, 10.5, 10.5, 0), c(-0.3, -4.4, 4.4, 0.3), col = a(col["orange"], 0.22), border = NA)
  segments(0, 0, 10.5, 0, lwd = 6, col = col["orange"])
  points(x, y, pch = 19, cex = 2.6, col = col["blue"])
}
thumbs[["regression-inference-t-f-tests"]] <- function() {
  set.seed(5); x <- seq(1, 10, length.out = 10)
  blank(c(0, 11), c(1, 12))
  for (i in 1:45) abline(lm(I(4 + 0.5 * x + rnorm(10, 0, 1.5)) ~ x), lwd = 3, col = a(col["blue"], 0.3))
  abline(4, 0.5, lwd = 9, col = col["orange"])
}
thumbs[["linear-regression-matrix-form"]] <- function() {
  X <- cbind(1, 1:7); H <- X %*% solve(t(X) %*% X) %*% t(X)
  blank(c(-0.7, 7.7), c(-0.4, 7.4))
  for (i in 1:7) for (j in 1:7) {
    h <- H[i, j]
    rect(j - 1 + 0.04, 7 - i + 0.04, j - 0.04, 8 - i - 0.04, border = NA,
         col = a(col[if (h < 0) "orange" else "blue"], min(1, 0.12 + 1.9 * abs(h))))
  }
  for (s in c(-0.35, 7.35)) {
    segments(s, -0.2, s, 7.2, lwd = 8, col = ink)
    k <- if (s < 0) 0.35 else -0.35
    segments(s, c(-0.2, 7.2), s + k, c(-0.2, 7.2), lwd = 8, col = ink)
  }
}
thumbs[["multiple-regression-multicollinearity"]] <- function() {
  set.seed(6); z <- rnorm(260); w <- rnorm(260)
  blank(c(-3.4, 3.4), c(-3.4, 3.4))
  segments(c(-3.4, 0), c(0, -3.4), c(3.4, 0), c(0, 3.4), lwd = 4, col = grey(0.8))
  points(z + 0.28 * w, -z + 0.28 * w, pch = 19, cex = 2, col = a(col["blue"], 0.55))
  points(0, 0, pch = 21, cex = 5, bg = col["orange"], col = "white", lwd = 4)
}
thumbs[["partial-correlation"]] <- function() {
  blank(c(0, 10), c(0, 7))
  t <- seq(0, 2 * pi, length.out = 200)
  polygon(3.4 + 2.2 * cos(t), 2.6 + 2.2 * sin(t), col = a(col["blue"], 0.45), border = NA)
  polygon(6.6 + 2.2 * cos(t), 2.6 + 2.2 * sin(t), col = a(col["orange"], 0.5), border = NA)
  polygon(5 + 2.2 * cos(t), 4.7 + 2.2 * sin(t), col = "white", border = ink, lwd = 5, lty = 2)
}
thumbs[["mediation-moderation"]] <- function() {
  blank(c(0, 10), c(0, 7))
  arrows(2.2, 2.2, 4, 4.6, lwd = 9, col = col["blue"], length = 0.35)
  arrows(6, 4.6, 7.8, 2.2, lwd = 9, col = col["blue"], length = 0.35)
  arrows(2.7, 1.4, 7.3, 1.4, lwd = 5, col = grey(0.65), length = 0.3, lty = 1)
  points(c(1.6, 5, 8.4), c(1.4, 5.5, 1.4), pch = 19, cex = 12, col = col[c("blue", "orange", "green")])
}
thumbs[["logistic-regression"]] <- function() {
  set.seed(9); x <- runif(44, -5, 5); y <- rbinom(44, 1, plogis(1.3 * x)); g <- seq(-5.5, 5.5, 0.05)
  blank(c(-5.5, 5.5), c(-0.12, 1.12))
  segments(-5.5, 0:1, 5.5, 0:1, lwd = 3, col = grey(0.8))
  lines(g, plogis(1.3 * g), lwd = 10, col = col["orange"])
  points(x, y, pch = 19, cex = 3, col = a(col[ifelse(y == 1, "red", "blue")], 0.65))
}
thumbs[["polynomial-regression-overfitting"]] <- function() {
  set.seed(4); x <- seq(0, 10, length.out = 15); y <- 5 + 3 * sin(x / 2) + rnorm(15, 0, 0.8); g <- seq(0, 10, 0.02)
  blank(c(-0.3, 10.3), c(-0.5, 10.5))
  lines(g, predict(lm(y ~ poly(x, 12)), data.frame(x = g)), lwd = 5, col = col["red"])
  lines(g, predict(lm(y ~ poly(x, 3)), data.frame(x = g)), lwd = 9, col = col["orange"])
  points(x, y, pch = 19, cex = 3.6, col = col["blue"])
}
thumbs[["nonlinear-models-linearisation"]] <- function() {
  set.seed(2); x <- seq(0, 6, length.out = 14); y <- exp(0.55 * x + rnorm(14, 0, 0.12)); g <- seq(0, 6, 0.05)
  blank(c(-0.2, 14.6), c(-1, 30))
  lines(g, exp(0.55 * g), lwd = 8, col = col["orange"]); points(x, y, pch = 19, cex = 2.8, col = col["blue"])
  arrows(6.9, 13, 8.1, 13, lwd = 9, col = ink, length = 0.3)
  lines(8.4 + g, 8 * 0.55 * g + 1, lwd = 8, col = col["orange"]); points(8.4 + x, 8 * log(y) + 1, pch = 19, cex = 2.8, col = col["blue"])
}
thumbs[["nls-curve-fitting-r"]] <- function() {
  x <- c(0.5, 1, 2, 3, 4, 6, 8, 10, 12, 15); y <- c(83, 75.3, 65.1, 51.2, 49, 36.3, 27.1, 24.3, 23.6, 21.6); g <- seq(0, 16, 0.05)
  blank(c(0, 16), c(5, 100))
  for (p in list(c(45, 20, 0.9), c(36, 38, 0.6), c(27, 58, 0.4))) lines(g, p[1] + p[2] * exp(-p[3] * g), lwd = 5, col = grey(0.75))
  lines(g, 18.9 + 72.6 * exp(-0.243 * g), lwd = 10, col = col["orange"])
  points(x, y, pch = 19, cex = 4, col = col["blue"])
}
thumbs[["regression-exercises"]] <- function() {
  x <- c(2, 4, 5, 7, 8, 10); y <- c(12, 17, 19, 26, 27, 34)
  blank(c(0.5, 11.5), c(5, 40))
  abline(lm(y ~ x), lwd = 9, col = col["orange"])
  points(x, y, pch = 19, cex = 5, col = col["blue"])
  text(3.2, 32, "?", cex = 11, font = 2, col = col["red"])
}
thumbs[["multivariate-normal-distribution"]] <- function() {
  g <- seq(-3.4, 3.4, length.out = 121); r <- 0.65
  D <- outer(g, g, function(p, q) exp(-(p^2 - 2 * r * p * q + q^2) / (2 * (1 - r^2))))
  blank(c(-3.4, 3.4), c(-3.4, 3.4))
  .filled.contour(g, g, D, c(0.02, 0.1, 0.25, 0.45, 0.7, 1.01), rev(hcl.colors(6, "Blues"))[2:6])
  abline(0, r, lwd = 7, col = col["orange"])
}
thumbs[["stochastic-processes-increments"]] <- function() {
  set.seed(31); w <- replicate(5, cumsum(c(0, sample(c(-1, 1), 60, TRUE))))
  blank(c(0, 60), range(w))
  rect(8, min(w), 20, max(w), col = a(col["orange"], 0.2), border = NA)
  rect(38, min(w), 50, max(w), col = a(col["green"], 0.2), border = NA)
  matlines(0:60, w, lty = 1, lwd = 6, col = col[c("blue", "red", "orange", "green")][c(1, 2, 3, 4, 1)])
}
thumbs[["markov-chains-transition-matrix"]] <- function() {
  blank(c(0, 10), c(0, 7)); X <- c(1.7, 5, 8.3); Y <- c(1.6, 5.5, 1.6)
  for (e in list(c(1, 2), c(2, 1), c(2, 3), c(3, 2), c(1, 3))) {
    d <- c(X[e[2]] - X[e[1]], Y[e[2]] - Y[e[1]]); u <- d / sqrt(sum(d^2)); p <- 0.3 * c(-u[2], u[1])
    arrows(X[e[1]] + 1.1 * u[1] + p[1], Y[e[1]] + 1.1 * u[2] + p[2], X[e[2]] - 1.2 * u[1] + p[1], Y[e[2]] - 1.2 * u[2] + p[2], lwd = 7, col = grey(0.55), length = 0.28)
  }
  points(X, Y, pch = 21, cex = 13, lwd = 6, bg = c(col["orange"], "white", "white"), col = ink)
}
thumbs[["chapman-kolmogorov-equation"]] <- function() {
  blank(c(0, 10), c(0, 6)); Y <- c(1, 3, 5); w <- c(0.25, 0.8, 0.45)
  for (k in 1:3) {
    segments(1.4, 3, 5, Y[k], lwd = 4 + 14 * w[k], col = a(col["blue"], 0.75))
    segments(5, Y[k], 8.6, 3, lwd = 4 + 14 * rev(w)[k], col = a(col["orange"], 0.8))
  }
  points(rep(5, 3), Y, pch = 21, cex = 8, lwd = 6, bg = "white", col = ink)
  points(c(1.4, 8.6), c(3, 3), pch = 21, cex = 11, lwd = 6, bg = c(col["blue"], col["orange"]), col = ink)
}
thumbs[["communicating-classes-markov-chains"]] <- function() {
  blank(c(0, 12), c(0, 7))
  X <- c(1.6, 3.4, 5.2, 8.4, 10.6); Y <- c(1.6, 5.2, 1.6, 4.9, 2.2)
  go <- function(i, j, k, l = 1) {
    d <- c(X[j] - X[i], Y[j] - Y[i]); u <- d / sqrt(sum(d^2))
    arrows(X[i] + 0.95 * u[1], Y[i] + 0.95 * u[2], X[j] - 1.05 * u[1], Y[j] - 1.05 * u[2], lwd = 7, lty = l, col = k, length = 0.25)
  }
  go(1, 2, col["blue"]); go(2, 3, col["blue"]); go(3, 1, col["blue"]); go(2, 4, grey(0.6), 2)
  d <- c(X[5] - X[4], Y[5] - Y[4]); u <- d / sqrt(sum(d^2))
  arrows(X[4] + 0.95 * u[1], Y[4] + 0.95 * u[2], X[5] - 1.05 * u[1], Y[5] - 1.05 * u[2], lwd = 7, col = col["orange"], length = 0.25, code = 3)
  points(X, Y, pch = 21, cex = 11, lwd = 7, bg = c(rep("white", 3), rep(col["orange"], 2)), col = c(rep(col["blue"], 3), rep(col["orange"], 2)))
}
thumbs[["recurrent-transient-periodic-states"]] <- function() {
  set.seed(18); s <- c(0, cumsum(sample(c(-1, 1), 70, TRUE))); r <- c(0, cumsum(sample(c(1, -1), 70, TRUE, c(0.68, 0.32))))
  blank(c(0, 70), range(s, r)); abline(h = 0, lwd = 4, col = grey(0.6))
  lines(0:70, r, lwd = 7, col = col["orange"]); lines(0:70, s, lwd = 7, col = col["blue"])
  z <- which(s == 0)[-1] - 1; points(z, rep(0, length(z)), pch = 19, cex = 3.4, col = col["red"])
}
thumbs[["absorbing-markov-chains"]] <- function() {
  blank(c(0, 100), c(-0.3, 10.3)); rect(0, 10, 100, 10.5, col = col["green"], border = NA); rect(0, -0.5, 100, 0, col = col["red"], border = NA)
  set.seed(23)
  for (k in 1:5) {
    x <- 5; while (tail(x, 1) > 0 && tail(x, 1) < 10 && length(x) < 100) x <- c(x, tail(x, 1) + sample(c(-1, 1), 1))
    h <- tail(x, 1); g <- if (h == 10) "green" else if (h == 0) "red" else "blue"
    lines(seq_along(x), x, lwd = 6, col = a(col[g], 0.85)); points(length(x), h, pch = 19, cex = 3.4, col = col[g])
  }
}
thumbs[["stationary-distribution-markov-chains"]] <- function() {
  f <- function(v) { for (i in 1:22) v <- c(v, tail(v, 1) * 0.94 + (1 - tail(v, 1)) * 0.12); v }
  blank(c(0, 22), c(0, 1)); abline(h = 2 / 3, lwd = 5, lty = 2, col = grey(0.55))
  s <- c(1, 0.85, 0.45, 0.2, 0); k <- col[c("blue", "green", "orange", "red", "blue")]
  for (i in 1:5) lines(0:22, f(s[i]), lwd = 8, col = k[i])
}
thumbs[["markov-chains-exercises"]] <- function() {
  blank(c(0, 10), c(0, 10)); set.seed(9); M <- matrix(runif(16), 4); M <- M / rowSums(M)
  for (i in 1:4) for (j in 1:4) rect(1.2 + 1.9 * (j - 1), 8.8 - 1.9 * i, 3 + 1.9 * (j - 1), 10.6 - 1.9 * i, col = a(col["blue"], min(1, 0.12 + 1.7 * M[i, j])), border = "white", lwd = 4)
  rect(1.2, 8.8 - 1.9 * 2, 1.2 + 1.9 * 3 + 1.8, 10.6 - 1.9 * 2, border = col["orange"], lwd = 9)
}
thumbs[["law-of-total-variance-random-sums"]] <- function() {
  blank(c(-4, 12), c(0, 0.62)); x <- seq(-4, 12, length.out = 400); m <- c(-1, 4, 8.6); s <- c(0.8, 1.1, 0.75); k <- col[c("blue", "orange", "green")]
  for (i in 1:3) { polygon(c(x, rev(x)), c(dnorm(x, m[i], s[i]), 0 * x), col = a(k[i], 0.35), border = k[i], lwd = 7); segments(m[i], 0, m[i], dnorm(0, 0, s[i]), lwd = 5, col = k[i]) }
  arrows(m[1], 0.58, m[3], 0.58, code = 3, lwd = 7, col = ink, length = 0.25)
}
thumbs[["branching-processes-mean-variance"]] <- function() {
  blank(c(-0.3, 4.3), c(-0.3, 8.3)); kid <- list(c(1, 2), c(2, 0, 3), c(1, 2, 0, 2, 1), c(0, 1, 2, 0, 1, 1)); y <- 4; k <- col[c("orange", "blue", "blue", "blue", "blue")]
  for (g in 1:4) {
    z <- if (g == 1) 2 else kid[[g]]; tot <- sum(z); yn <- seq(0, 8, length.out = tot + 2)[2:(tot + 1)]; p <- rep(seq_along(z), z)
    segments(g - 1, y[p], g, yn, lwd = 7, col = grey(0.65)); points(rep(g - 1, length(y)), y, pch = 19, cex = 5, col = ifelse(z[seq_along(y)] == 0, col["red"], k[g])); y <- yn
    if (g < 4) kid[[g + 1]] <- rep_len(kid[[g + 1]], tot)
  }
  points(rep(4, length(y)), y, pch = 19, cex = 5, col = col["blue"])
}
thumbs[["extinction-probability-branching"]] <- function() {
  G <- function(s) (1 + 3 * s + 2 * s^3) / 6; blank(c(0, 1), c(0, 1)); s <- seq(0, 1, 0.01)
  segments(0, 0, 1, 1, lwd = 6, col = grey(0.6)); lines(s, G(s), lwd = 9, col = col["blue"]); v <- 0
  for (i in 1:7) { w <- G(v); lines(c(v, v, w), c(v, w, w), lwd = 6, col = col["orange"]); v <- w }
  points((sqrt(3) - 1) / 2, (sqrt(3) - 1) / 2, pch = 19, cex = 5, col = col["red"])
}
thumbs[["time-to-extinction-branching"]] <- function() {
  g <- cumsum(c(0, 0.5, 1 / 6, 1 / 12, 1 / 20, 1 / 30, 1 / 42, 1 / 56, 1 / 72)); p <- diff(g)
  blank(c(0.3, 8.7), c(0, 0.55))
  for (i in 1:8) rect(i - 0.36, 0, i + 0.36, p[i], border = NA, col = if (i == 1) col["orange"] else col["blue"])
  s <- seq(1, 8.6, 0.1); lines(s, 0.5 / s + 0.06, lwd = 7, lty = 2, col = col["red"]); segments(0.4, 0, 8.7, 0, lwd = 6, col = ink)
}
thumbs[["branching-processes-exercises"]] <- function() {
  blank(c(-0.4, 4.4), c(-0.5, 4.5)); y <- list(2, c(0.6, 3.4), c(0, 1.2, 2.8, 4), seq(-0.3, 4.3, length.out = 8))
  for (g in 1:3) for (i in seq_along(y[[g]])) for (j in 0:1) segments((g - 1) * 1.4, y[[g]][i], g * 1.4, y[[g + 1]][2 * i - j], lwd = 6, col = grey(0.65))
  k <- col[c("orange", "green", "blue", "red")]; for (g in 1:4) points(rep((g - 1) * 1.4, length(y[[g]])), y[[g]], pch = 19, cex = c(8, 6, 4.6, 3.2)[g], col = k[g])
}
thumbs[["poisson-process"]] <- function() {
  set.seed(5); t <- cumsum(rexp(9, 1)); m <- max(t) + 0.6
  blank(c(0, m), c(-1.6, 9.3)); segments(0, 0, m, 9 * m / max(t) * 0.92, lwd = 5, lty = 2, col = grey(0.6))
  lines(c(0, rep(t, each = 2), m), rep(0:9, each = 2), lwd = 8, col = col["blue"])
  segments(0, -1, m, -1, lwd = 6, col = ink); points(t, rep(-1, 9), pch = 19, cex = 3.2, col = col["red"])
}
thumbs[["merging-splitting-poisson-processes"]] <- function() {
  blank(c(0, 10), c(-0.3, 4.3)); u <- c(0.4, 1.3, 2.6, 3.5); v <- c(0.9, 2.1, 3.1)
  s <- seq(0, 1, 0.05); w <- 3 * s^2 - 2 * s^3
  lines(c(0, 4 + 2.2 * s), c(4, 4 - 2 * w), lwd = 9, col = col["blue"]); lines(c(0, 4 + 2.2 * s), c(0, 2 * w), lwd = 9, col = col["orange"])
  segments(6.2, 2, 10, 2, lwd = 9, col = ink)
  points(u, rep(4, 4), pch = 19, cex = 4.6, col = col["blue"]); points(v, rep(0, 3), pch = 19, cex = 4.6, col = col["orange"])
  points(c(6.8, 7.5, 8.1, 8.9, 9.6), rep(2, 5), pch = 19, cex = 4.6, col = col[c("blue", "orange", "blue", "blue", "orange")])
}
thumbs[["continuous-time-markov-chains"]] <- function() {
  t <- c(0, 1.9, 3.1, 3.7, 5.6, 6.4, 8.2, 10); k <- c(1, 2, 3, 1, 2, 1, 2)
  blank(c(-0.2, 10.2), c(0.5, 3.5)); cc <- col[c("blue", "orange", "red")]
  for (i in 1:3) segments(0, i, 10, i, lwd = 3, lty = 3, col = grey(0.75))
  for (i in 2:7) segments(t[i], k[i - 1], t[i], k[i], lwd = 5, col = grey(0.55))
  for (i in 1:7) segments(t[i], k[i], t[i + 1], k[i], lwd = 16, col = cc[k[i]])
}
thumbs[["stationary-distribution-continuous-time"]] <- function() {
  blank(c(-0.6, 10.6), c(-0.4, 4.4)); x <- c(1.6, 5.5, 9)
  for (i in 1:2) { arrows(x[i] + 1.4, 2.7, x[i + 1] - 1.2, 2.7, lwd = 7, length = 0.22, col = ink); arrows(x[i + 1] - 1.2, 1.3, x[i] + 1.4, 1.3, lwd = 7, length = 0.22, col = grey(0.55)) }
  points(x, rep(2, 3), pch = 19, cex = c(25, 21, 15), col = col[c("blue", "orange", "red")])
}
thumbs[["mm1-queue-number-in-system"]] <- function() {
  blank(c(-0.4, 10.4), c(-0.6, 4.6)); segments(0, 0.9, 7.6, 0.9, lwd = 6, col = ink)
  points(c(0.9, 2.3, 3.7, 5.1, 6.5), rep(1.75, 5), pch = 19, cex = 9.5, col = c(a(col["blue"], 0.35), a(col["blue"], 0.55), a(col["blue"], 0.7), a(col["blue"], 0.85), col["blue"]))
  rect(7.9, 0.9, 10, 3, border = NA, col = col["orange"]); points(8.95, 1.95, pch = 19, cex = 9.5, col = "white")
}
thumbs[["mm1-queue-waiting-times"]] <- function() {
  blank(c(-0.6, 10), c(0, 1.05)); rect(-0.4, 0, 0.4, 0.95, border = NA, col = col["green"])
  x <- seq(0.9, 9.2, length.out = 12); for (i in seq_along(x)) rect(x[i], 0, x[i] + 0.6, 0.78 * exp(-0.28 * (x[i] - 0.9)), border = NA, col = if (i > 7) col["red"] else col["blue"])
  segments(-0.6, 0, 10, 0, lwd = 6, col = ink)
}
thumbs[["poisson-queues-exercises"]] <- function() {
  blank(c(0, 10), c(-0.3, 4.3)); x <- c(0, 0.8, 1.7, 2.1, 3.3, 4.6, 5.2, 5.6, 6.1, 7.4, 8.3, 9.1, 10); y <- c(0, 1, 2, 3, 2, 1, 2, 3, 4, 3, 2, 3)
  for (i in 1:12) rect(x[i], 0, x[i + 1], y[i], border = NA, col = a(col["blue"], 0.25))
  lines(c(0, rep(x[2:12], each = 2), 10), rep(y, each = 2), lwd = 9, col = col["blue"]); segments(0, 1.95, 10, 1.95, lwd = 6, lty = 2, col = col["red"]); segments(0, 0, 10, 0, lwd = 6, col = ink)
}
thumbs[["time-series-stationarity-autocorrelation"]] <- function() {
  set.seed(4); t <- 1:72; y <- 0.05 * t + 1.1 * sin(2 * pi * t / 12) + rnorm(72, 0, 0.18)
  blank(c(0, 73), c(min(y) - 0.3, max(y) + 0.3)); lines(t, 0.05 * t, lwd = 7, lty = 2, col = col["red"]); lines(t, y, lwd = 9, col = col["blue"])
}
thumbs[["white-noise-random-walk"]] <- function() {
  set.seed(12); n <- 150; blank(c(0, n), c(-28, 28)); s <- 0:n
  for (i in 1:14) lines(s, c(0, cumsum(rnorm(n))), lwd = 3, col = grey(0.8))
  lines(s, 2 * sqrt(s), lwd = 6, lty = 2, col = col["red"]); lines(s, -2 * sqrt(s), lwd = 6, lty = 2, col = col["red"])
  lines(s, c(0, cumsum(rnorm(n))), lwd = 9, col = col["blue"])
}
thumbs[["autoregressive-models-ar"]] <- function() {
  blank(c(-2.1, 2.1), c(-1.1, 1.1)); polygon(c(-2, 2, 0), c(-1, -1, 1), border = NA, col = a(col["green"], 0.45))
  s <- seq(-2, 2, 0.05); polygon(c(s, 2, -2), c(-s^2 / 4, -1, -1), border = NA, col = a(col["blue"], 0.75))
  polygon(c(-2, 2, 0), c(-1, -1, 1), border = ink, lwd = 7); points(1.3, -0.7, pch = 19, cex = 6, col = col["orange"])
}
thumbs[["moving-average-models-ma"]] <- function() {
  blank(c(-0.7, 8.7), c(-0.15, 1.05)); r <- c(1, 0.62, 0.34, 0, 0, 0, 0, 0, 0)
  segments(-0.6, 0, 8.6, 0, lwd = 6, col = ink)
  for (i in 1:9) if (r[i] > 0) rect(i - 1.32, 0, i - 0.68, r[i], border = NA, col = if (i == 1) col["blue"] else col["orange"]) else points(i - 1, 0, pch = 19, cex = 3.4, col = col["blue"])
  segments(2.6, -0.1, 2.6, 0.95, lwd = 6, lty = 2, col = col["red"])
}
thumbs[["arma-arima-models"]] <- function() {
  set.seed(9); u <- as.numeric(arima.sim(list(ar = 0.7, ma = 0.4), 120)); x <- cumsum(u)
  s <- function(v, a, b) a + (b - a) * (v - min(v)) / diff(range(v))
  blank(c(0, 121), c(0, 10)); lines(1:120, s(x, 4.6, 9.8), lwd = 10, col = col["blue"]); lines(1:120, s(u, 0.2, 3.4), lwd = 6, col = col["orange"])
}
thumbs[["time-series-least-squares"]] <- function() {
  s <- seq(-1, 1, 0.02); blank(c(-1.05, 1.05), c(-0.05, 1.1)); y <- 0.12 + 0.62 * (s - 0.3)^2
  lines(s, y, lwd = 11, col = col["blue"]); segments(0.3, 0, 0.3, 0.12, lwd = 6, lty = 2, col = col["red"]); points(0.3, 0.12, pch = 19, cex = 6, col = col["red"])
  points(-0.65, 0.12 + 0.62 * 0.95^2, pch = 19, cex = 6, col = col["orange"]); segments(-1.05, 0, 1.05, 0, lwd = 6, col = ink)
}
thumbs[["time-series-maximum-likelihood"]] <- function() {
  s <- seq(-1, 1, 0.01); blank(c(-1.05, 1.05), c(-0.03, 1.1))
  lines(s, 0.98 * exp(-(s - 0.35)^2 / (2 * 0.12^2)), lwd = 11, col = col["blue"]); lines(s, 0.5 * exp(-(s - 0.2)^2 / (2 * 0.36^2)), lwd = 9, col = col["orange"])
  segments(0.35, 0, 0.35, 0.98, lwd = 6, lty = 2, col = col["red"]); points(0.35, 0.98, pch = 19, cex = 6, col = col["red"]); segments(-1.05, 0, 1.05, 0, lwd = 6, col = ink)
}
thumbs[["time-series-forecasting-intervals"]] <- function() {
  set.seed(21); x <- as.numeric(arima.sim(list(ar = 0.85), 60)); x <- c(x, 3.2); h <- 0:30; m <- 3.2 * 0.85^h; r <- 1.96 * sqrt((1 - 0.85^(2 * h)) / (1 - 0.85^2))
  blank(c(0, 92), range(x, m - r, m + r) + c(-0.3, 0.3)); polygon(c(61 + h, rev(61 + h)), c(m - r, rev(m + r)), border = NA, col = a(col["orange"], 0.35))
  lines(1:61, x, lwd = 8, col = col["blue"]); lines(61 + h, m, lwd = 10, col = col["red"])
}
thumbs[["time-series-model-identification"]] <- function() {
  blank(c(0.3, 8.7), c(-0.2, 2.35)); r <- 0.9 * 0.72^(0:7); p <- c(0.9, 0.03, -0.06, 0.05, -0.03, 0.05, -0.04, 0.03)
  rect(0.4, 1.17, 8.6, 1.33, border = NA, col = a(col["blue"], 0.18)); rect(0.4, -0.08, 8.6, 0.08, border = NA, col = a(col["blue"], 0.18))
  for (i in 1:8) { rect(i - 0.28, 1.25, i + 0.28, 1.25 + r[i], border = NA, col = col["blue"]); rect(i - 0.28, 0, i + 0.28, p[i], border = NA, col = col["orange"]) }
  segments(0.4, c(1.25, 0), 8.6, c(1.25, 0), lwd = 6, col = ink)
}
thumbs[["time-series-residual-diagnostics"]] <- function() {
  set.seed(6); w <- rnorm(46); blank(c(0, 47), c(-3.4, 3.4)); rect(0, -1.96, 47, 1.96, border = NA, col = a(col["blue"], 0.16)); w[31] <- 2.9
  segments(1:46, 0, 1:46, w, lwd = 5, col = grey(0.75)); points(1:46, w, pch = 19, cex = 2.6, col = ifelse(abs(w) > 1.96, col["red"], col["blue"])); segments(0, 0, 47, 0, lwd = 6, col = ink)
}
thumbs[["time-series-case-study-r"]] <- function() {
  x <- as.numeric(WWWusage); f <- predict(arima(x[1:90], order = c(3, 1, 0)), 10); m <- c(x[90], f$pred); r <- c(0, 1.96 * f$se)
  blank(c(1, 100), c(75, 285)); polygon(c(90:100, 100:90), c(m - r, rev(m + r)), border = NA, col = a(col["orange"], 0.4)); lines(1:90, x[1:90], lwd = 10, col = col["blue"]); lines(90:100, x[90:100], lwd = 10, col = col["green"]); lines(90:100, m, lwd = 8, col = col["red"])
}
thumbs[["arima-exercises"]] <- function() {
  blank(c(-1.9, 1.9), c(-1.25, 1.25)); u <- seq(0, 2 * pi, length.out = 200); polygon(cos(u), sin(u), border = ink, lwd = 7, col = a(col["blue"], 0.18)); segments(-1.8, 0, 1.8, 0, lwd = 4, col = grey(0.6)); segments(0, -1.2, 0, 1.2, lwd = 4, col = grey(0.6))
  points(c(1, 0.5, 0.5), c(0, 0.62, -0.62), pch = 19, cex = 5.5, col = c(col["red"], col["green"], col["green"])); points(-0.6, 0, pch = 15, cex = 5, col = col["orange"])
}
thumbs[["state-space-models"]] <- function() {
  blank(c(0.4, 5.6), c(-0.45, 2.45)); y <- c(1.7, 1.95, 1.75, 2.05, 1.9); z <- c(0.35, 0.1, 0.4, 0.15, 0.3)
  segments(1:5, y, 1:5, z, lwd = 7, lty = 3, col = grey(0.55)); arrows(1:4 + 0.22, y[-5], 2:5 - 0.24, y[-1], lwd = 8, length = 0.2, col = ink)
  points(1:5, y, pch = 21, cex = 9, lwd = 6, col = col["orange"], bg = a(col["orange"], 0.35)); points(1:5, z, pch = 15, cex = 7.5, col = col["blue"])
}
thumbs[["arma-state-space-form"]] <- function() {
  blank(c(-0.2, 9), c(-1.15, 1.15)); q <- matrix(c(0.8, 0.45, 0.25, 0.75, 0, 0.25, 0.4, 0, 0), 3); for (i in 1:3) for (j in 1:3) rect(j - 0.95, 1 - (i - 1) * 0.68, j - 0.05, 1 - (i - 1) * 0.68 - 0.6, border = ink, lwd = 5, col = a(col["blue"], 0.08 + q[i, j]))
  p <- c(1, ARMAtoMA(c(1.3, -0.75), 0, 11)); x <- 3.8 + (0:11) * 0.45; segments(x, 0, x, p * 0.72, lwd = 20, lend = 1, col = col["orange"]); segments(3.5, 0, 9, 0, lwd = 6, col = ink)
}
thumbs[["local-level-linear-trend-models"]] <- function() {
  set.seed(12); m <- cumsum(rnorm(60, 0.05, 0.45)); x <- m + rnorm(60, 0, 1.3); blank(c(0, 61), range(x) + c(-0.4, 0.4))
  points(1:60, x, pch = 19, cex = 2.6, col = grey(0.65)); lines(1:60, m, lwd = 12, col = col["orange"])
}
thumbs[["prediction-error-decomposition"]] <- function() {
  blank(c(-0.2, 11), c(-0.2, 6.2)); for (i in 1:6) for (j in 1:i) rect(j - 0.95, 6 - i, j - 0.05, 6.9 - i, border = NA, col = if (i == j) col["orange"] else a(col["blue"], 0.75 - 0.11 * (i - j)))
  v <- c(1.9, -1.2, 0.8, 1.5, -2, 1.1); segments(6.7 + 0:5 * 0.75, 3, 6.7 + 0:5 * 0.75, 3 + v, lwd = 24, lend = 1, col = col["green"]); segments(6.2, 3, 10.9, 3, lwd = 6, col = ink)
}
thumbs[["kalman-filter-intuition"]] <- function() {
  u <- seq(90, 112, 0.05); d <- list(dnorm(u, 98, 2.6), dnorm(u, 104.5, 1.9), dnorm(u, 102.2, 1.3)); blank(c(90, 112), c(-0.01, 0.33)); k <- col[c("blue", "green", "orange")]
  for (i in 1:3) { polygon(c(u, rev(u)), c(d[[i]], 0 * u), border = NA, col = a(k[i], 0.25)); lines(u, d[[i]], lwd = 11, col = k[i]) }; segments(90, 0, 112, 0, lwd = 6, col = ink)
}
thumbs[["kalman-filter-recursions"]] <- function() {
  n <- 7; x <- c(2.2, 3.6, 2.9, 4.4, 3.7, 4.9, 5.3); m <- 0; P <- 9; blank(c(0.3, 7.7), c(-1.2, 6.9)); o <- NULL; for (t in 1:n) { P <- P + 0.5; K <- P / (P + 1); m <- m + K * (x[t] - m); P <- (1 - K) * P; o <- rbind(o, c(m, 1.96 * sqrt(P))) }
  o <- rbind(c(1.4, 2.4), o[-1, ]); segments(1:n, o[, 1] - o[, 2], 1:n, o[, 1] + o[, 2], lwd = 30, lend = 1, col = a(col["orange"], 0.35)); lines(1:n, o[, 1], lwd = 10, col = col["orange"]); points(1:n, o[, 1], pch = 19, cex = 4, col = col["orange"]); points(1:n, x + c(0.9, 0.5, -0.8, 0.7, -0.8, 0.6, 0.5), pch = 15, cex = 3.6, col = col["blue"])
}
thumbs[["kalman-filter-prediction-step"]] <- function() {
  u <- seq(0, 2 * pi, length.out = 150); blank(c(-3, 25), c(-5.6, 5.8)); p <- 3; k <- 0; v <- 3; cl <- col[c("blue", "green", "orange")]
  for (i in 0:2) { b <- k / sqrt(p); d <- sqrt(v - b^2); x <- i * 8 + 1.35 * sqrt(p) * cos(u); y <- 2.1 * (b * cos(u) + d * sin(u)); polygon(x, y, border = cl[i + 1], lwd = 10, col = a(cl[i + 1], 0.25)); points(i * 8, 0, pch = 19, cex = 4, col = cl[i + 1]); p <- p + 2 * k + v; k <- k + v }
}
thumbs[["kalman-filter-update-gain"]] <- function() {
  K <- seq(0, 1, 0.01); y <- (1 - K)^2 * 0.9 + K^2 * 1.3; m <- 0.9 / 2.2; blank(c(-0.03, 1.03), c(-0.05, 1.4)); lines(K, (1 - K)^2 * 0.9, lwd = 8, lty = 2, col = col["blue"]); lines(K, K^2 * 1.3, lwd = 8, lty = 2, col = col["green"]); lines(K, y, lwd = 13, col = col["orange"])
  segments(m, 0, m, 0.9 * 1.3 / 2.2, lwd = 6, lty = 3, col = ink); points(m, 0.9 * 1.3 / 2.2, pch = 19, cex = 6, col = col["red"]); segments(0, 0, 1, 0, lwd = 6, col = ink)
}
thumbs[["kalman-filter-from-scratch-r"]] <- function() {
  x <- as.numeric(Nile)[1:70]; g <- 26:48; m <- 0; P <- 1e7; e <- s <- numeric(70); for (t in 1:70) { P <- P + 1469; if (!(t %in% g)) { K <- P / (P + 15099); m <- m + K * (x[t] - m); P <- (1 - K) * P }; e[t] <- m; s[t] <- 1.96 * sqrt(P) }
  blank(c(1, 70), c(420, 1400)); polygon(c(1:70, 70:1), c(e - s, rev(e + s)), border = NA, col = a(col["orange"], 0.35)); points((1:70)[-g], x[-g], pch = 19, cex = 2.4, col = col["blue"]); lines(1:70, e, lwd = 11, col = col["orange"])
}
thumbs[["kalman-filter-applications"]] <- function() {
  set.seed(5); u <- seq(0, 2 * pi, length.out = 60); x <- 3 * sin(u); y <- 1.6 * sin(2 * u); blank(c(-3.6, 3.6), c(-2.4, 2.4)); lines(x, y, lwd = 26, col = grey(0.86))
  points(x + rnorm(60, 0, 0.28), y + rnorm(60, 0, 0.28), pch = 19, cex = 2.3, col = a(col["blue"], 0.75)); lines(x + 0.07 * sin(9 * u), y + 0.07 * cos(7 * u), lwd = 9, col = col["orange"])
}
thumbs[["kalman-filter-steady-state"]] <- function() {
  blank(c(-0.2, 12), c(-1, 46)); k <- col[c("blue", "green", "red", "orange")]; s <- c(44, 24, 0, 34)
  for (i in 1:4) { p <- s[i]; o <- p; for (t in 1:12) { p <- p * 14 / (p + 14) + 3; o <- c(o, p) }; lines(0:12, o, lwd = 10, col = k[i]); points(0, s[i], pch = 19, cex = 4.5, col = k[i]) }
  h <- (3 + sqrt(9 + 4 * 3 * 14)) / 2; segments(0, h, 12, h, lwd = 6, lty = 2, col = ink)
}
thumbs[["diffuse-initialisation"]] <- function() {
  u <- seq(-6, 6, 0.05); blank(c(-6, 6), c(-0.02, 1.02)); s <- c(3.8, 1.6, 0.7); k <- col[c("blue", "green", "orange")]; h <- c(0.2, 0.48, 1); m <- c(0, 0.7, 1.4)
  for (i in 1:3) { d <- h[i] * exp(-(u - m[i])^2 / (2 * s[i]^2)); polygon(c(-6, u, 6), c(0, d, 0), border = NA, col = a(k[i], 0.25)); lines(u, d, lwd = 11, col = k[i]) }; segments(-6, 0, 6, 0, lwd = 6, col = ink)
}
thumbs[["kalman-smoothing"]] <- function() {
  set.seed(9); n <- 60; mu <- cumsum(rnorm(n, 0, 0.55)); x <- mu + rnorm(n, 0, 1.3); m <- P <- numeric(n); m[1] <- x[1]; P[1] <- 1.7; for (t in 2:n) { p <- P[t - 1] + 0.3; K <- p / (p + 1.7); m[t] <- m[t - 1] + K * (x[t] - m[t - 1]); P[t] <- (1 - K) * p }
  s <- m; for (t in (n - 1):1) s[t] <- m[t] + P[t] / (P[t] + 0.3) * (s[t + 1] - m[t]); blank(c(0, 61), range(x) + c(-0.3, 0.3)); points(1:n, x, pch = 19, cex = 2.3, col = grey(0.7)); lines(1:n, m, lwd = 7, col = col["blue"]); lines(1:n, s, lwd = 13, col = col["orange"])
}
thumbs[["forecasting-local-level"]] <- function() {
  x <- as.numeric(Nile)[31:80]; h <- 0:28; m <- mean(tail(x, 8)); w <- 2 * sqrt(4000 + h * 1469 + 15099); blank(c(1, 79), range(x, m - w, m + w)); polygon(c(50 + h, rev(50 + h)), c(m - w, rev(m + w)), border = NA, col = a(col["orange"], 0.35))
  lines(1:50, x, lwd = 8, col = col["blue"]); lines(50 + h, rep(m, 29), lwd = 13, col = col["orange"])
}
thumbs[["forecasting-local-linear-trend"]] <- function() {
  x <- as.numeric(BJsales)[60:100]; h <- 0:25; m <- x[41] + 0.95 * h; w <- 1.6 * sqrt(1.4 * h + 0.114 * h^3 / 3 + 0.3 * h^2); d <- x[41] + 0.95 * (1 - 0.88^h) / 0.12; blank(c(1, 66), range(x, m - w, m + w)); polygon(c(41 + h, rev(41 + h)), c(m - w, rev(m + w)), border = NA, col = a(col["orange"], 0.32))
  lines(1:41, x, lwd = 12, col = col["blue"]); lines(41 + h, m, lwd = 12, col = col["orange"]); lines(41 + h, d, lwd = 9, lty = 2, col = col["green"])
}
thumbs[["state-space-exercises"]] <- function() {
  blank(c(0, 9), c(0, 6)); y <- c(4.7, 3, 1.3); segments(1.9, y, 8.4, y, lwd = 9, col = grey(0.82)); points(rep(0.95, 3), y, pch = 22, cex = 7, lwd = 8, col = col["blue"], bg = "white")
  for (i in 1:3) lines(c(0.68, 0.9, 1.35), y[i] + c(0.02, -0.3, 0.42), lwd = 11, col = col["green"]); set.seed(3); for (i in 1:3) { u <- seq(1.9, 8.4, length.out = 25); m <- y[i] + 0.55 * sin(u * 1.2 + i); points(u, m + rnorm(25, 0, 0.28), pch = 19, cex = 1.7, col = col["blue"]); lines(u, m, lwd = 9, col = col["orange"]) }
}
thumbs[["non-gaussian-state-space-models"]] <- function() {
  x <- as.numeric(discoveries); blank(c(0, 101), c(0, 12.6)); segments(1:100, 0, 1:100, x, lwd = 6, lend = 1, col = a(col["blue"], 0.6)); r <- lowess(1:100, x, f = 0.3)$y; u <- 1:100
  polygon(c(u, rev(u)), c(r * 0.62, rev(r * 1.55)), border = NA, col = a(col["orange"], 0.35)); lines(u, r, lwd = 12, col = col["orange"]); segments(0, 0, 101, 0, lwd = 6, col = ink)
}
thumbs[["extended-unscented-kalman-filter"]] <- function() {
  u <- seq(-0.6, 3.4, 0.02); f <- function(x) x^2; blank(c(-0.6, 3.6), c(-2.4, 11)); lines(u, f(u), lwd = 13, col = ink); lines(u, f(1.4) + 2.8 * (u - 1.4), lwd = 8, lty = 2, col = col["red"]); p <- c(0.2, 1.4, 2.6); points(p, f(p), pch = 19, cex = 6, col = col["green"])
  d <- 2 * exp(-(u - 1.4)^2 / (2 * 0.69^2)); polygon(c(-0.6, u, 3.4), c(-2.4, -2.4 + d, -2.4), border = NA, col = a(col["blue"], 0.5))
}
thumbs[["particle-filters"]] <- function() {
  set.seed(8); blank(c(0.3, 5.7), c(-3.4, 3.4)); m <- c(-1.6, 0.4, 1.7, 0.9, -0.3); s <- c(1.1, 0.85, 0.6, 0.45, 0.4)
  for (t in 1:5) { y <- rnorm(26, m[t], s[t]); points(t + runif(26, -0.16, 0.16), y, pch = 19, cex = 1.2 + 4.5 * exp(-(y - m[t])^2 / (0.8 * s[t]^2)), col = a(col["orange"], 0.5)) }
  lines(1:5, m, lwd = 9, col = col["blue"]); points(1:5, m, pch = 19, cex = 4, col = col["blue"])
}
thumbs[["bayesian-statistics-prior-posterior"]] <- function() {
  u <- seq(0, 1, 0.004); d <- list(dbeta(u, 4, 6), dbeta(u, 16, 5), dbeta(u, 19, 10)); k <- col[c("blue", "green", "orange")]; blank(c(0, 1), c(-0.12, 4.9))
  for (i in 1:3) { polygon(c(0, u, 1), c(0, d[[i]], 0), border = NA, col = a(k[i], 0.22)); lines(u, d[[i]], lwd = 11, col = k[i]) }; segments(0, 0, 1, 0, lwd = 6, col = ink)
}
thumbs[["bayesian-time-series-models"]] <- function() {
  set.seed(6); x <- cumsum(rnorm(26, 0, 0.5)) + rnorm(26, 0, 0.7); h <- 0:16; blank(c(1, 42.5), c(min(x) - 4.6, max(x) + 4.6)); m <- mean(tail(x, 4))
  for (i in 1:22) { q <- c(0, abs(rnorm(1, 0, 0.75)))[2]; lines(26 + h, m + c(0, cumsum(rnorm(16, 0, q))), lwd = 4, col = a(col["orange"], 0.45)) }; lines(1:26, x, lwd = 11, col = col["blue"]); points(26, x[26], pch = 19, cex = 4, col = col["blue"])
}
thumbs[["markov-chains-for-mcmc"]] <- function() {
  w <- c(1, 2, 4, 6, 3, 2, 5, 3); blank(c(0.3, 8.7), c(-1.6, 6.6)); rect(1:8 - 0.38, 0, 1:8 + 0.38, w, col = a(col["blue"], 0.75), border = NA)
  set.seed(4); p <- c(1, 2, 3, 4, 4, 5, 6, 7, 7, 8); y <- -1.2 + 0.0 * p; for (i in 1:7) { u <- seq(0, pi, length.out = 30); lines(i + 0.5 - 0.5 * cos(u), w[i] + (w[i + 1] - w[i]) * (1 - cos(u)) / 2 + 0.75 * sin(u), lwd = 7, col = col["orange"]) }
  points(1:8, w, pch = 19, cex = 4, col = col["orange"]); segments(0.4, 0, 8.6, 0, lwd = 6, col = ink)
}
thumbs[["metropolis-hastings"]] <- function() {
  u <- seq(-4, 6, 0.02); d <- function(t) 0.6 * exp(-(t + 0.8)^2 / 1.6) + 0.95 * exp(-(t - 2.6)^2 / 1.1); blank(c(-4, 6), c(-0.12, 1.2)); polygon(c(-4, u, 6), c(0, d(u), 0), border = NA, col = a(col["blue"], 0.25)); lines(u, d(u), lwd = 11, col = col["blue"])
  p <- c(-2.6, -1.6, -0.7, 0.1, 1.2, 2.1, 2.7); points(p, d(p), pch = 19, cex = 4.2, col = col["orange"]); arrows(2.7, d(2.7), 4.2, d(4.2), lwd = 8, col = col["red"], length = 0.3, lty = 1); points(4.35, d(4.35), pch = 4, cex = 4.5, lwd = 11, col = col["red"])
}
thumbs[["gibbs-sampler"]] <- function() {
  set.seed(12); r <- 0.8; k <- sqrt(1 - r^2); an <- seq(0, 2 * pi, 0.02); blank(c(-5.2, 5.2), c(-3.1, 3.1)); for (q in c(2.45, 1.4)) polygon(q * cos(an) * 1.5, q * (r * cos(an) + k * sin(an)), border = col["blue"], lwd = 7, col = a(col["blue"], 0.14))
  x <- -2.4; y <- 2.6; P <- c(x, y); for (i in 1:9) { x <- r * y + k * rnorm(1); P <- rbind(P, c(x, y)); y <- r * x + k * rnorm(1); P <- rbind(P, c(x, y)) }; lines(P[, 1] * 1.5, P[, 2], lwd = 7, col = col["orange"]); points(P[, 1] * 1.5, P[, 2], pch = 19, cex = 2.4, col = col["orange"])
}
thumbs[["mcmc-convergence-diagnostics"]] <- function() {
  set.seed(3); n <- 90; blank(c(1, n), c(-4.4, 4.4)); k <- col[c("blue", "orange", "green", "red")]; s <- c(4, -4, 2.6, -2.4)
  for (i in 1:4) { z <- numeric(n); z[1] <- s[i]; for (t in 2:n) z[t] <- 0.9 * z[t - 1] + rnorm(1, 0, 0.42); lines(1:n, z, lwd = 6, col = a(k[i], 0.85)) }
}
thumbs[["ffbs-state-space-mcmc"]] <- function() {
  set.seed(5); x <- as.numeric(Nile)[10:60]; n <- length(x); e <- 15000; h <- 1500; m <- P <- numeric(n); a0 <- 1100; R <- 1e5
  for (t in 1:n) { K <- R / (R + e); m[t] <- a0 + K * (x[t] - a0); P[t] <- (1 - K) * R; a0 <- m[t]; R <- P[t] + h }
  M <- replicate(22, { u <- numeric(n); u[n] <- rnorm(1, m[n], sqrt(P[n])); for (t in (n - 1):1) { J <- P[t] / (P[t] + h); u[t] <- rnorm(1, m[t] + J * (u[t + 1] - m[t]), sqrt((1 - J) * P[t])) }; u })
  blank(c(1, n), range(x)); points(1:n, x, pch = 19, cex = 1.8, col = col["grey"]); for (i in 1:22) lines(1:n, M[, i], lwd = 3, col = a(col["orange"], 0.45)); lines(1:n, rowMeans(M), lwd = 11, col = col["blue"])
}
thumbs[["bayes-mcmc-exercises"]] <- function() {
  set.seed(9); u <- seq(-4, 4, 0.02); d <- function(t) dnorm(t, -0.2, 0.95) * 2.4; blank(c(-4, 4), c(-1.15, 1.15)); x <- numeric(1500); for (i in 2:1500) { y <- x[i - 1] + rnorm(1, 0, 1.6); x[i] <- if (runif(1) < d(y) / d(x[i - 1])) y else x[i - 1] }
  h <- hist(x, breaks = seq(-5, 5, 0.4), plot = FALSE); rect(h$breaks[-26], 0, h$breaks[-1] - 0.05, h$density * 2.4, border = NA, col = a(col["blue"], 0.7)); lines(u, d(u), lwd = 11, col = col["orange"])
  k <- seq_len(70); lines(-4 + 8 * (k - 1) / 69, -0.6 + 0.17 * x[k + 200], lwd = 5, col = col["green"]); segments(-4, 0, 4, 0, lwd = 6, col = ink)
}

slugs <- basename(list.dirs("el/posts", recursive = FALSE))
missing <- setdiff(slugs, names(thumbs))
if (length(missing)) message("Χωρίς μικρογραφία: ", paste(missing, collapse = ", "))
for (s in intersect(names(thumbs), slugs)) {
  f <- file.path("el/posts", s, "thumbnail.png")
  png(f, width = 900, height = 600, res = 110, bg = "white")
  par(mar = c(0.6, 0.6, 0.6, 0.6))
  thumbs[[s]]()
  dev.off()
  file.copy(f, file.path("en/posts", s, "thumbnail.png"), overwrite = TRUE)
}
cat("OK:", length(intersect(names(thumbs), slugs)), "μικρογραφίες\n")
