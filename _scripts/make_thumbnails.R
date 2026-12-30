# Μικρογραφίες (thumbnails) των άρθρων για τη λίστα άρθρων και την κοινοποίηση
# σε κοινωνικά δίκτυα (og:image). Χωρίς κείμενο σε κάποια γλώσσα, ώστε η ίδια
# εικόνα να χρησιμεύει και στο el/ και στο en/.
#
# Εκτέλεση από τη ρίζα του αποθετηρίου:   Rscript _scripts/make_thumbnails.R
# Γράφει το thumbnail.png στο el/posts/<slug>/ και στο en/posts/<slug>/.
# Για νέο άρθρο: πρόσθεσε μια συνάρτηση στη λίστα `thumbs` και ξανατρέξε.

col <- c(blue = "#4e79a7", orange = "#f28e2b", red = "#e15759", teal = "#76b7b2",
         green = "#59a14f", yellow = "#edc948", purple = "#b07aa1", grey = "#bab0ac")
ink <- "#33415c"
a <- function(x, al) grDevices::adjustcolor(x, alpha.f = al)

# άξονες· asp = 1 όπου χρειάζονται ίσες κλίμακες
axes <- function(xlim, ylim, asp = NA) {
  plot.new(); plot.window(xlim, ylim, asp = asp)
  abline(h = 0, v = 0, col = a(ink, 0.35), lwd = 2)
}

thumbs <- list()

thumbs[["inverse-trig-functions"]] <- function() {
  # το ημίτονο στο [−π/2, π/2] και η συμμετρική του ως προς την y = x
  axes(c(-3.3, 3.3), c(-2.1, 2.1), asp = 1)
  abline(0, 1, col = a(ink, 0.35), lwd = 3, lty = 3)
  x <- seq(-5, 5, length.out = 600); lines(x, sin(x), col = a(col["blue"], 0.3), lwd = 5); lines(sin(x), x, col = a(col["orange"], 0.3), lwd = 5)
  x <- seq(-pi / 2, pi / 2, length.out = 300)
  lines(x, sin(x), col = col["blue"], lwd = 12); lines(sin(x), x, col = col["orange"], lwd = 12)
  points(c(-pi / 2, pi / 2), c(-1, 1), pch = 19, cex = 2.6, col = col["blue"])
  points(c(-1, 1), c(-pi / 2, pi / 2), pch = 19, cex = 2.6, col = col["orange"])
}

thumbs[["inverse-trig-derivatives"]] <- function() {
  # η arctan με την εφαπτομένη της, πάνω από το εμβαδόν κάτω από την 1/(1 + x²)
  axes(c(-4.2, 4.2), c(-1.9, 1.9))
  x <- seq(-4.5, 4.5, length.out = 600); u <- seq(0, 1.5, length.out = 200)
  polygon(c(0, u, 1.5), c(0, 1 / (1 + u^2), 0), col = a(col["green"], 0.45), border = NA)
  lines(x, 1 / (1 + x^2), col = col["green"], lwd = 8)
  lines(x, atan(x), col = col["blue"], lwd = 11)
  m <- 1 / (1 + 1.5^2); segments(1.5 - 1.7, atan(1.5) - 1.7 * m, 1.5 + 1.7, atan(1.5) + 1.7 * m, col = col["orange"], lwd = 7)
  points(1.5, atan(1.5), pch = 21, cex = 3.6, bg = col["orange"], col = "white", lwd = 3)
}

thumbs[["number-e-logarithm"]] <- function() {
  # οι eˣ και ln x, συμμετρικές ως προς την y = x, και η εφαπτομένη με υποεφαπτομένη 1
  axes(c(-4, 4), c(-2.2, 3.6), asp = 1)
  abline(0, 1, col = a(ink, 0.35), lwd = 3, lty = 3)
  polygon(c(0, 1, 1), c(0, 0, exp(1)), col = a(col["green"], 0.3), border = NA)
  x <- seq(-6, 2, length.out = 500)
  lines(x, exp(x), col = col["blue"], lwd = 12); lines(exp(x), x, col = col["orange"], lwd = 12)
  segments(0, 0, 1.25, 1.25 * exp(1), col = col["red"], lwd = 7)
  segments(0, 0, 1, 0, col = col["green"], lwd = 10)
  points(1, exp(1), pch = 21, cex = 3.6, bg = col["red"], col = "white", lwd = 3)
}

thumbs[["hyperbolic-functions"]] <- function() {
  # αλυσίδα με κρίκους που κρέμεται από δύο σημεία, και η αντίστοιχη παραβολή
  plot.new(); plot.window(c(-1.5, 1.5), c(-1.85, 0.15), asp = 1)
  k <- uniroot(function(k) k * (cosh(1 / k) - 1) - 1.6, c(0.1, 10))$root
  x <- seq(-1, 1, length.out = 400)
  lines(x, 1.6 * x^2 - 1.6, col = a(col["blue"], 0.8), lwd = 6, lty = 2)
  # κρίκοι σε ίσα μήκη τόξου: s = k sinh(x / k)
  s <- seq(-k * sinh(1 / k), k * sinh(1 / k), length.out = 33); u <- k * asinh(s / k)
  lines(x, k * (cosh(x / k) - 1) - 1.6, col = col["orange"], lwd = 9)
  points(u, k * (cosh(u / k) - 1) - 1.6, pch = 21, cex = 2.2, bg = "white", col = col["orange"], lwd = 5)
  segments(-1.45, 0, 1.45, 0, col = ink, lwd = 10)
  points(c(-1, 1), c(0, 0), pch = 19, cex = 3, col = ink)
}

thumbs[["inverse-hyperbolic"]] <- function() {
  # η cosh με μια οριζόντια ευθεία: δύο λύσεις, κρατάμε τη θετική
  axes(c(-3, 3), c(-0.6, 3.4), asp = 1)
  x <- seq(-2.2, 0, length.out = 300); lines(x, cosh(x), col = a(col["blue"], 0.3), lwd = 11)
  x <- seq(0, 2.2, length.out = 300); lines(x, cosh(x), col = col["blue"], lwd = 12)
  y <- acosh(2.4); abline(h = 2.4, col = col["red"], lwd = 6, lty = 2)
  segments(-y, 0, -y, 2.4, col = a(ink, 0.35), lwd = 5, lty = 3); segments(y, 0, y, 2.4, col = col["green"], lwd = 9)
  points(-y, 2.4, pch = 21, cex = 3.4, bg = col["grey"], col = "white", lwd = 3)
  points(y, 2.4, pch = 21, cex = 3.8, bg = col["orange"], col = "white", lwd = 3)
}

thumbs[["antiderivative-dx"]] <- function() {
  # πεδίο κλίσεων της f(x) = x και τρεις παράγουσές της
  axes(c(-3, 3), c(-1.9, 2.1), asp = 1)
  g <- expand.grid(x = seq(-3, 3, 0.5), y = seq(-2, 2, 0.5)); k <- 0.17 / sqrt(1 + g$x^2)
  segments(g$x - k, g$y - k * g$x, g$x + k, g$y + k * g$x, col = "#8aa39f", lwd = 4)
  x <- seq(-3, 3, length.out = 400)
  lines(x, x^2 / 2 - 1.5, col = a(col["blue"], 0.7), lwd = 9)
  lines(x, x^2 / 2 + 1, col = a(col["blue"], 0.7), lwd = 9)
  lines(x, x^2 / 2 - 0.25, col = col["orange"], lwd = 12)
}

thumbs[["integration-by-parts"]] <- function() {
  # το ορθογώνιο f·g χωρισμένο από την καμπύλη (g, f) = (eᵗ, t)
  axes(c(-0.3, 4.3), c(-0.25, 1.75))
  t <- seq(0, 1.4, length.out = 300); g <- exp(t); b <- max(g)
  polygon(c(g, b, 1), c(t, 0, 0), col = a(col["blue"], 0.45), border = NA)
  polygon(c(g, 0, 0, 1), c(t, 1.4, 0, 0), col = a(col["orange"], 0.45), border = NA)
  rect(0, 0, b, 1.4, border = ink, lwd = 6, lty = 2)
  lines(g, t, col = ink, lwd = 11)
  points(b, 1.4, pch = 21, cex = 3.6, bg = col["orange"], col = "white", lwd = 3)
}

thumbs[["substitution"]] <- function() {
  # οι ίδιες λωρίδες πριν και μετά την u = x²: ίσα εμβαδά ανά χρώμα
  plot.new(); plot.window(c(-0.1, 3.05), c(-0.15, 1.55), asp = 1)
  e <- seq(0, 1.2, length.out = 7); cols <- rep(c("#4e79a7", "#9ecae1"), 3); cols[5] <- "#f28e2b"
  for (i in 1:6) {
    x <- seq(e[i], e[i + 1], length.out = 40)
    polygon(c(x, rev(x)), c(2 * x * cos(x^2), 0 * x), col = cols[i], border = "white", lwd = 3)
    u <- x^2
    polygon(1.55 + c(u, rev(u)), c(cos(u), 0 * u), col = cols[i], border = "white", lwd = 3)
  }
  x <- seq(0, 1.2, length.out = 200)
  lines(x, 2 * x * cos(x^2), col = ink, lwd = 9); lines(1.55 + x^2, cos(x^2), col = ink, lwd = 9)
  segments(c(-0.08, 1.47), 0, c(1.28, 3.05), 0, col = ink, lwd = 5)
}

thumbs[["trig-hyperbolic-substitution"]] <- function() {
  # ημικύκλιο y = √(4 − x²) και υπερβολή y = √(x² − 4), με ορθογώνιο τρίγωνο
  axes(c(-3.6, 3.6), c(-0.4, 2.9), asp = 1)
  t <- 0.75; polygon(c(0, 2 * sin(t), 2 * sin(t)), c(0, 0, 2 * cos(t)), col = a(col["green"], 0.3), border = NA)
  v <- seq(-pi / 2, pi / 2, length.out = 300); lines(2 * sin(v), 2 * cos(v), col = col["blue"], lwd = 12)
  v <- seq(0, 1.35, length.out = 200)
  lines(2 * cosh(v), 2 * sinh(v), col = col["orange"], lwd = 12); lines(-2 * cosh(v), 2 * sinh(v), col = col["orange"], lwd = 12)
  segments(0, 0, 2 * sin(t), 2 * cos(t), col = ink, lwd = 7)
  segments(0, 0, 2 * sin(t), 0, col = col["red"], lwd = 9); segments(2 * sin(t), 0, 2 * sin(t), 2 * cos(t), col = col["green"], lwd = 9)
  points(2 * sin(t), 2 * cos(t), pch = 21, cex = 3.4, bg = col["orange"], col = "white", lwd = 3)
}

thumbs[["trig-powers"]] <- function() {
  # η sin²x χωρίζει το ορθογώνιο ύψους 1 σε δύο ίσα εμβαδά
  plot.new(); plot.window(c(-0.1, 2 * pi + 0.1), c(-0.5, 1.5))
  x <- seq(0, 2 * pi, length.out = 500); y <- sin(x)^2
  polygon(c(x, rev(x)), c(y, 0 * x), col = a(col["orange"], 0.6), border = NA)
  polygon(c(x, rev(x)), c(y, 0 * x + 1), col = a(col["blue"], 0.45), border = NA)
  rect(0, 0, 2 * pi, 1, border = ink, lwd = 7); lines(x, y, col = ink, lwd = 12)
}

thumbs[["zero-equals-one"]] <- function() {
  # 0 = 1 πάνω στην οικογένεια ln x + c
  plot.new(); plot.window(c(0, 5), c(-1.6, 1.6))
  x <- seq(0.01, 5, length.out = 500)
  for (k in seq(-5, 3, 0.5)) lines(x, log(x) + k, col = a(col["blue"], 0.35), lwd = 6)
  text(1.25, 0, "0", cex = 13, font = 2, col = ink); text(3.75, 0, "1", cex = 13, font = 2, col = ink)
  text(2.5, 0.03, "=", cex = 11, font = 2, col = ink)
  segments(2.2, -0.75, 2.8, 0.75, col = col["red"], lwd = 20)
}

thumbs[["irrational-functions"]] <- function() {
  # έξι παράγοντες t: δύο ομάδες των τριών (τετραγωνική ρίζα) και τρεις ομάδες των δύο (κυβική)
  plot.new(); plot.window(c(0, 7.2), c(0, 4.2))
  for (r in 1:2) {
    d <- c(2, 3)[r]; y <- c(2.35, 0.45)[r]; cl <- col[c("blue", "orange")[r]]
    for (i in 0:5) {
      x <- 0.25 + i * 1.05 + (i %/% (6 / d)) * 0.22
      rect(x, y, x + 0.92, y + 1.4, col = cl, border = NA)
      text(x + 0.46, y + 0.68, "t", cex = 6, font = 4, col = "white")
    }
  }
}

thumbs[["partial-fractions"]] <- function() {
  # η (x − 1)/((x + 1)(x + 2)) και τα δύο απλά κλάσματά της
  plot.new(); plot.window(c(-5, 3), c(-6, 6)); abline(h = 0, col = "grey60", lwd = 3)
  abline(v = c(-2, -1), col = "grey70", lwd = 3, lty = 2)
  for (b in list(c(-5, -2), c(-2, -1), c(-1, 3))) {
    x <- seq(b[1] + 0.004, b[2] - 0.004, length.out = 600)
    lines(x, -2 / (x + 1) + 3 / (x + 2), col = ink, lwd = 13)
    lines(x, -2 / (x + 1), col = col["blue"], lwd = 7)
    lines(x, 3 / (x + 2), col = col["orange"], lwd = 7)
  }
}

thumbs[["sqrt-tan-integral"]] <- function() {
  # το εμβαδόν κάτω από την √(tan x)
  plot.new(); plot.window(c(-0.05, 1.62), c(-0.15, 3.3))
  x <- seq(0, 1.2, length.out = 400)
  polygon(c(x, 1.2, 0), c(sqrt(tan(x)), 0, 0), col = a(col["blue"], 0.35), border = NA)
  abline(h = 0, v = 0, col = "grey60", lwd = 3); abline(v = pi / 2, col = "grey70", lwd = 3, lty = 2)
  x <- seq(0, 1.478, length.out = 800); lines(x, sqrt(tan(x)), col = ink, lwd = 13)
  text(0.45, 2.35, expression(integral(sqrt(tan ~ italic(x)) ~ d * italic(x))), cex = 4.6, col = ink)
}

thumbs[["riemann-sums"]] <- function() {
  # ορθογώνια με ύψος την τιμή στο μέσο κάθε υποδιαστήματος
  g <- function(x) 1.3 + sin(1.15 * x) + 0.18 * x
  plot.new(); plot.window(c(-0.2, 5.2), c(-0.1, 3))
  h <- 0.5; m <- seq(h / 2, 5 - h / 2, h)
  rect(m - h / 2, 0, m + h / 2, g(m), col = a(col["blue"], 0.4), border = col["blue"], lwd = 4)
  abline(h = 0, col = "grey50", lwd = 4)
  x <- seq(0, 5, length.out = 400); lines(x, g(x), col = ink, lwd = 13)
  points(m, g(m), pch = 19, cex = 3, col = col["orange"])
}

thumbs[["integral-vs-area"]] <- function() {
  # θετικό και αρνητικό μέρος της sin x
  plot.new(); plot.window(c(-0.2, 6.5), c(-1.35, 1.35))
  x <- seq(0, pi, length.out = 200)
  polygon(x, sin(x), col = a(col["blue"], 0.55), border = NA)
  polygon(x + pi, -sin(x), col = a(col["orange"], 0.6), border = NA)
  abline(h = 0, col = "grey50", lwd = 4)
  z <- seq(0, 2 * pi, length.out = 400); lines(z, sin(z), col = ink, lwd = 13)
  text(pi / 2, 0.45, "+", cex = 11, font = 2, col = "white"); text(3 * pi / 2, -0.42, "\u2212", cex = 11, font = 2, col = "white")
}

thumbs[["first-fundamental-theorem"]] <- function() {
  # εμβαδόν ως το x και η επόμενη λεπτή λωρίδα
  g <- function(x) 1.25 + sin(1.5 * x)
  plot.new(); plot.window(c(-0.15, 5.4), c(-0.1, 2.4))
  x <- seq(0, 3.7, length.out = 300); polygon(c(x, 3.7, 0), c(g(x), 0, 0), col = a(col["blue"], 0.4), border = NA)
  x <- seq(3.7, 4.1, length.out = 60); polygon(c(x, 4.1, 3.7), c(g(x), 0, 0), col = col["orange"], border = NA)
  abline(h = 0, col = "grey50", lwd = 4)
  x <- seq(0, 5.3, length.out = 400); lines(x, g(x), col = ink, lwd = 13)
  segments(3.7, 0, 3.7, g(3.7), col = col["green"], lwd = 14)
}

thumbs[["second-fundamental-theorem"]] <- function() {
  # τα σκαλιά της G αθροίζονται στη συνολική μεταβολή G(b) - G(a)
  g <- function(x) 1.2 * x + (1 - cos(1.6 * x)) / 1.6
  plot.new(); plot.window(c(-0.15, 4.75), c(-0.15, 5.1)); abline(h = 0, col = "grey50", lwd = 4)
  k <- seq(0, 3.2, 0.8)
  segments(k, g(k), k + 0.8, g(k), col = "grey70", lwd = 5)
  segments(k + 0.8, g(k), k + 0.8, g(k + 0.8), col = col[c("blue", "orange", "blue", "orange", "blue")], lwd = 20, lend = 1)
  x <- seq(0, 4, length.out = 400); lines(x, g(x), col = ink, lwd = 12)
  segments(4.55, g(k), 4.55, g(k + 0.8), col = col[c("blue", "orange", "blue", "orange", "blue")], lwd = 34, lend = 1)
}

thumbs[["definite-integral-techniques"]] <- function() {
  # περιττή συνάρτηση: τα δύο μέρη αναιρούνται
  g <- function(x) (x * cos(x))^3
  plot.new(); plot.window(c(-1.35, 1.35), c(-0.2, 0.2))
  x <- seq(0, 1.2, length.out = 200)
  polygon(c(x, 1.2, 0), c(g(x), 0, 0), col = a(col["blue"], 0.55), border = NA)
  polygon(-c(x, 1.2, 0), -c(g(x), 0, 0), col = a(col["orange"], 0.6), border = NA)
  abline(h = 0, v = 0, col = "grey50", lwd = 4)
  z <- seq(-1.32, 1.32, length.out = 500); lines(z, g(z), col = ink, lwd = 13)
}

thumbs[["reduction-formulas"]] <- function() {
  # οι δυνάμεις του sin x, από n = 6 ως n = 0
  plot.new(); plot.window(c(-0.03, 1.6), c(-0.03, 1.08))
  x <- seq(0, pi / 2, length.out = 400)
  polygon(c(x, pi / 2), c(sin(x)^6, 0), col = a(col["blue"], 0.45), border = NA)
  abline(h = 0, col = "grey50", lwd = 4)
  cl <- c("green", "orange", "blue"); k <- c(1, 2, 4)
  for (i in 1:3) lines(x, sin(x)^k[i], col = col[cl[i]], lwd = 9)
  lines(x, sin(x)^6, col = ink, lwd = 13)
}

thumbs[["binomial-theorem-induction"]] <- function() {
  # τρίγωνο του Pascal με χρωματισμένους τους περιττούς
  plot.new(); plot.window(c(-4.1, 4.1), c(-7.5, 0.55), asp = 1)
  for (n in 0:7) for (k in 0:n) {
    v <- choose(n, k); x <- k - n / 2; odd <- v %% 2 == 1
    symbols(x, -n * 0.98, circles = 0.45, inches = FALSE, add = TRUE, bg = if (odd) col["blue"] else "#e9edef", fg = NA)
    text(x, -n * 0.98, v, cex = 2, font = 2, col = if (odd) "white" else ink)
  }
}

thumbs[["pi-less-than-22-7"]] <- function() {
  # το εμβαδόν που είναι ίσο με 22/7 - π
  g <- function(x) x^4 * (1 - x)^4 / (1 + x^2) * 1000
  plot.new(); plot.window(c(-0.03, 1.03), c(-0.1, 5.6))
  x <- seq(0, 1, length.out = 400)
  polygon(x, g(x), col = a(col["blue"], 0.45), border = NA); abline(h = 0, col = "grey50", lwd = 4)
  lines(x, g(x), col = ink, lwd = 13)
  text(0.5, 4.6, expression(pi < frac(22, 7)), cex = 5.2, col = ink)
}

thumbs[["limits-existence"]] <- function() {
  # sin(1/x) κοντά στο 0 με δύο ακολουθίες που δίνουν διαφορετικές τιμές
  plot.new(); plot.window(c(0, 0.33), c(-1.25, 1.25))
  u <- seq(3, 90, by = 0.01)
  abline(h = 0, col = "grey60", lwd = 4)
  lines(1 / u, sin(u), col = a(ink, 0.55), lwd = 5)
  n <- 0:7
  points(1 / (2 * n[-1] * pi + pi / 2), rep(1, 7), pch = 19, cex = 4.2, col = col["blue"])
  points(1 / (2 * n * pi + 3 * pi / 2), rep(-1, 8), pch = 19, cex = 4.2, col = col["red"])
}

thumbs[["lhopital-change-of-variable"]] <- function() {
  # sqrt(1 - exp(-x^2)) / x: όριο 1 από δεξιά και -1 από αριστερά
  g <- function(x) sqrt(1 - exp(-x^2)) / x
  plot.new(); plot.window(c(-3, 3), c(-1.25, 1.25))
  abline(h = 0, v = 0, col = "grey60", lwd = 4)
  x <- seq(0.02, 3, length.out = 300)
  lines(x, g(x), col = col["blue"], lwd = 14); lines(-x, g(-x), col = col["red"], lwd = 14)
  points(c(0, 0), c(1, -1), pch = 21, bg = "white", col = c(col["blue"], col["red"]), cex = 5, lwd = 9)
}

thumbs[["improper-integrals-infinite"]] <- function() {
  # το χωρίο κάτω από την 1/x^2 συνεχίζεται ως το άπειρο, με εμβαδόν 1
  plot.new(); plot.window(c(0.6, 6.4), c(-0.12, 1.1))
  x <- seq(1, 6, length.out = 400)
  polygon(c(1, x, 6), c(0, 1 / x^2, 0), col = a(col["blue"], 0.45), border = NA)
  arrows(0.6, 0, 6.4, 0, col = "grey50", lwd = 6, length = 0.3)
  lines(x, 1 / x^2, col = ink, lwd = 13); segments(1, 0, 1, 1, col = ink, lwd = 7)
  text(4.2, 0.62, expression(integral(frac(dx, x^2), 1, infinity) == 1), cex = 4, col = ink)
}

thumbs[["improper-integrals-singular"]] <- function() {
  # 1/x^2 στο [-1, 1]: θετική, με ανωμαλία στο 0
  plot.new(); plot.window(c(-1.08, 1.08), c(-0.6, 13))
  x <- seq(0.28, 1, length.out = 300)
  for (s in c(-1, 1)) {
    polygon(s * c(0.28, x, 1), c(0, 1 / x^2, 0), col = a(col["blue"], 0.45), border = NA)
    lines(s * x, 1 / x^2, col = ink, lwd = 13)
  }
  abline(h = 0, col = "grey50", lwd = 5)
  segments(0, 0, 0, 13, col = col["red"], lwd = 8, lty = 2)
  text(0.68, 9.5, "-2 ?", cex = 6, font = 2, col = col["red"])
}

thumbs[["improper-convergence-tests"]] <- function() {
  # exp(-x^2) κάτω από την exp(-x) για x >= 1
  plot.new(); plot.window(c(0.9, 4.1), c(-0.03, 0.42))
  x <- seq(1, 4, length.out = 400)
  polygon(c(1, x, 4), c(0, exp(-x), 0), col = a(col["orange"], 0.35), border = NA)
  polygon(c(1, x, 4), c(0, exp(-x^2), 0), col = a(col["blue"], 0.6), border = NA)
  abline(h = 0, col = "grey50", lwd = 5)
  lines(x, exp(-x), col = col["orange"], lwd = 13); lines(x, exp(-x^2), col = col["blue"], lwd = 13)
  text(2.9, 0.3, expression(e^{-x^2} <= e^{-x}), cex = 5, col = ink)
}

thumbs[["gamma-function"]] <- function() {
  # η καμπύλη x! = Γ(x + 1) περνά από τα παραγοντικά
  plot.new(); plot.window(c(-0.75, 3.4), c(-0.3, 7))
  x <- seq(-0.85, 3.1, length.out = 500)
  abline(h = 0, col = "grey60", lwd = 4)
  lines(x, gamma(x + 1), col = col["blue"], lwd = 14)
  points(0:3, factorial(0:3), pch = 19, cex = 5, col = col["orange"])
  text(1.1, 5.2, expression(Gamma(n + 1) == n * "!"), cex = 4.6, col = ink)
}

thumbs[["convolution"]] <- function() {
  # δύο παλμοί που επικαλύπτονται και το τρίγωνο της συνέλιξης
  plot.new(); plot.window(c(-2.3, 2.3), c(-0.1, 2.3))
  rect(-1, 0, 1, 1, col = a(col["blue"], 0.4), border = col["blue"], lwd = 9)
  rect(-0.2, 0, 1.8, 1, col = a(col["red"], 0.3), border = col["red"], lwd = 9)
  lines(c(-2.3, -2, 0, 2, 2.3), c(0, 0, 2, 0, 0), col = col["green"], lwd = 15)
  abline(h = 0, col = "grey50", lwd = 4)
}

thumbs[["areas-plane-regions"]] <- function() {
  # χωρίο ανάμεσα στις y = x^2 και x + y = 2, με κατακόρυφες τομές
  plot.new(); plot.window(c(-2.5, 1.7), c(-0.4, 4.6))
  x <- seq(-2, 1, length.out = 300)
  polygon(c(x, rev(x)), c(x^2, 2 - rev(x)), col = a(col["blue"], 0.3), border = NA)
  abline(h = 0, v = 0, col = "grey60", lwd = 4)
  s <- seq(-1.8, 0.8, by = 0.2); segments(s, s^2, s, 2 - s, col = col["orange"], lwd = 9)
  x <- seq(-2.15, 1.6, length.out = 300)
  lines(x, x^2, col = ink, lwd = 13); lines(c(-2.5, 1.7), c(4.5, 0.3), col = ink, lwd = 13)
}

thumbs[["volumes-disks"]] <- function() {
  # σφαίρα κομμένη σε δίσκους
  plot.new(); plot.window(c(-1.6, 1.75), c(-1.05, 1.05), asp = 1)
  n <- 7; h <- 2 / n; th <- seq(-pi / 2, pi / 2, length.out = 80); tt <- seq(0, 2 * pi, length.out = 160)
  for (k in 1:n) {
    p <- -1 + (k - 1) * h; r <- sqrt(1 - (p + h / 2)^2); q <- p + h
    polygon(c(p - 0.2 * r * cos(th), rev(q + 0.2 * r * cos(th))), c(r * sin(th), rev(r * sin(th))), col = "#9ecae1", border = col["blue"], lwd = 6)
    polygon(q + 0.2 * r * cos(tt), r * sin(tt), col = "#c6dff0", border = col["blue"], lwd = 6)
  }
  lines(cos(tt), sin(tt), col = col["red"], lwd = 10)
}

thumbs[["volumes-shells"]] <- function() {
  # ομόκεντρα κελύφη κάτω από την y = sin x
  plot.new(); plot.window(c(-3.4, 3.4), c(-1, 1.75))
  tt <- seq(0, 2 * pi, length.out = 200); lo <- seq(pi, 2 * pi, length.out = 100); e <- 0.22; k <- 1.25
  for (x in c(2.75, 2.1, 1.35, 0.65)) {
    h <- k * sin(x)
    polygon(c(x * cos(lo), rev(x * cos(lo))), c(e * x * sin(lo), h + e * x * sin(rev(lo))), col = "#9ecae1", border = col["blue"], lwd = 7)
    polygon(x * cos(tt), h + e * x * sin(tt), col = "#dcebf6", border = col["blue"], lwd = 7)
  }
  x <- seq(0, pi, length.out = 200); lines(x, k * sin(x), col = col["red"], lwd = 12)
}

thumbs[["arc-length"]] <- function() {
  # αστροειδής με εγγεγραμμένες χορδές
  plot.new(); plot.window(c(-1.7, 1.7), c(-1.06, 1.06), asp = 1)
  t <- seq(0, 2 * pi, length.out = 600); s <- seq(0, 2 * pi, length.out = 13)
  polygon(cos(t)^3, sin(t)^3, col = a(col["blue"], 0.18), border = NA)
  lines(cos(t)^3, sin(t)^3, col = col["blue"], lwd = 14)
  lines(cos(s)^3, sin(s)^3, col = col["red"], lwd = 7); points(cos(s)^3, sin(s)^3, pch = 19, cex = 3.2, col = ink)
}

thumbs[["surfaces-of-revolution"]] <- function() {
  # η σάλπιγγα του Γαβριήλ
  plot.new(); plot.window(c(0.6, 9.2), c(-1.1, 1.1))
  x <- seq(1, 9.2, length.out = 400); tt <- seq(0, 2 * pi, length.out = 200); th <- seq(-pi / 2, pi / 2, length.out = 80)
  polygon(c(x, rev(x)), c(1 / x, -1 / rev(x)), col = "#f3cf9a", border = NA)
  lines(x, 1 / x, col = "#c0702a", lwd = 12); lines(x, -1 / x, col = "#c0702a", lwd = 12)
  for (s in c(1.6, 2.4, 3.4, 4.7, 6.3)) lines(s + 0.28 * cos(th) / s, sin(th) / s, col = "#c0702a", lwd = 5)
  polygon(1 + 0.28 * cos(tt), sin(tt), col = "#fbe9cf", border = "#c0702a", lwd = 12)
}

thumbs[["work-and-charge"]] <- function() {
  # έργο ελατηρίου: 1 προς 3
  plot.new(); plot.window(c(-0.1, 2.1), c(-0.1, 3.1))
  xs <- c(0, 0.08, rep(seq(0.16, 1.44, length.out = 9), 1), 1.52, 1.6)
  lines(xs, 2.72 + c(0, 0, rep(c(0.22, -0.22), 5)[1:9], 0, 0), col = "#33415c", lwd = 9)
  rect(1.6, 2.44, 1.9, 3, col = "#f28e2b", border = NA)
  polygon(c(0, 1, 1), c(0, 0, 1.1), col = "#9ecae1", border = NA)
  polygon(c(1, 2, 2, 1), c(0, 0, 2.2, 1.1), col = "#f6c08a", border = NA)
  segments(0, 0, 2.1, 0, col = "#777777", lwd = 5); segments(0, 0, 2, 2.2, col = "#33415c", lwd = 12)
}

thumbs[["sequence-limits"]] <- function() {
  # sin n / n μέσα σε ζώνη
  n <- 1:22; v <- sin(n) / n; e <- 0.14
  plot.new(); plot.window(c(0, 23), c(-0.4, 0.95))
  rect(0, -e, 23, e, col = "#cfe8d8", border = NA)
  segments(0, 0, 23, 0, col = "#2f7d4f", lwd = 6)
  points(n, v, pch = 16, cex = 4.2, col = ifelse(abs(v) < e, "#2f7d4f", "#e15759"))
}

thumbs[["sequence-tests-sin-n"]] <- function() {
  # οι όροι sin n και μια ζώνη
  n <- 1:130; v <- sin(n); y <- 0.45; e <- 0.12
  plot.new(); plot.window(c(0, 131), c(-1.05, 1.05))
  rect(0, y - e, 131, y + e, col = "#cfe8d8", border = NA)
  hit <- abs(v - y) < e
  points(n, v, pch = 16, cex = ifelse(hit, 3.2, 2.4), col = ifelse(hit, "#2f7d4f", "#8fabc9"))
}

thumbs[["geometric-series-paradoxes"]] <- function() {
  # 1/2 + 1/4 + 1/8 + ... = 1 σε ορθογώνιο 2:1
  plot.new(); plot.window(c(0, 1.6), c(0, 1), asp = 1)
  cl <- c("#4e79a7", "#f28e2b", "#59a14f", "#9ecae1", "#e8b36b", "#8cc58f", "#c9d3de", "#f3cf9a")
  x <- 0; y <- 0; w <- 1.6; h <- 1
  for (i in 1:8) {
    if (i %% 2) { rect(x, y, x + w / 2, y + h, col = cl[i], border = "white", lwd = 7); x <- x + w / 2; w <- w / 2 }
    else { rect(x, y + h / 2, x + w, y + h, col = cl[i], border = "white", lwd = 7); h <- h / 2 }
  }
  rect(x, y, x + w, y + h, col = "#dfe6ee", border = "white", lwd = 3)
}

thumbs[["series-convergence-tests"]] <- function() {
  # ορθογώνια 1/n και η καμπύλη 1/x
  plot.new(); plot.window(c(1, 8), c(0, 1.02))
  for (n in 1:7) rect(n, 0, n + 1, 1 / n, col = "#d3e3f1", border = "#4e79a7", lwd = 6)
  x <- seq(1, 8, length.out = 300)
  polygon(c(1, x, 8), c(0, 1 / x, 0), col = "#f28e2b66", border = NA)
  lines(x, 1 / x, col = "#c96a10", lwd = 12); segments(1, 0, 8, 0, col = "#555555", lwd = 6)
}

thumbs[["alternating-series-rearrangements"]] <- function() {
  # αναδιάταξη με στόχο 1,5
  p <- 1; q <- 2; s <- 0; S <- 0
  for (i in 1:32) { if (s <= 1.5) { s <- s + 1 / p; p <- p + 2 } else { s <- s - 1 / q; q <- q + 2 }; S <- c(S, s) }
  plot.new(); plot.window(c(0, 32), c(0, 1.85))
  segments(0, 0, 32, 0, col = "#999999", lwd = 6)
  segments(0, 1.5, 32, 1.5, col = "#c62828", lwd = 8, lty = 2)
  lines(0:32, S, col = "#4e79a7", lwd = 11)
  points(0:32, S, pch = 16, cex = 2, col = "#33587c")
}

thumbs[["radius-of-convergence"]] <- function() {
  # πολυώνυμα της γεωμετρικής που συγκλίνουν μόνο στο (-1, 1)
  plot.new(); plot.window(c(-1.6, 1.6), c(-2.5, 5))
  rect(-1, -2.5, 1, 5, col = "#dcefe2", border = NA)
  x <- seq(-1.6, 1.6, length.out = 600)
  cl <- c("#9ecae1", "#6fa3cc", "#4e79a7", "#33587c")
  for (i in 1:4) { n <- c(3, 6, 11, 20)[i]; y <- (1 - x^n) / (1 - x); y[y > 5.2 | y < -2.7] <- NA; lines(x, y, col = cl[i], lwd = 9) }
  y <- 1 / (1 - x); y[x > 0.985 | y > 5.2] <- NA; lines(x, y, col = "#f28e2b", lwd = 12)
  segments(c(-1, 1), -2.5, c(-1, 1), 5, col = "#2f7d4f", lwd = 7, lty = 2)
  segments(-1.6, 0, 1.6, 0, col = "#777777", lwd = 4)
}

thumbs[["term-by-term"]] <- function() {
  # arctan x και μερικά αθροίσματα
  plot.new(); plot.window(c(-1.5, 1.5), c(-1.4, 1.4))
  rect(-1, -1.4, 1, 1.4, col = "#dcefe2", border = NA)
  segments(-1.5, 0, 1.5, 0, col = "#777777", lwd = 4); segments(0, -1.4, 0, 1.4, col = "#777777", lwd = 4)
  x <- seq(-1.5, 1.5, length.out = 600)
  cl <- c("#9ecae1", "#6fa3cc", "#4e79a7", "#33587c")
  for (i in 1:4) { y <- 0 * x; for (n in 0:(c(2, 3, 6, 11)[i] - 1)) y <- y + (-1)^n * x^(2 * n + 1) / (2 * n + 1); y[abs(y) > 1.42] <- NA; lines(x, y, col = cl[i], lwd = 9) }
  lines(x, atan(x), col = "#f28e2b", lwd = 13)
}

thumbs[["taylor-theorem"]] <- function() {
  # sin x και πολυώνυμα Taylor
  plot.new(); plot.window(c(-7, 7), c(-2.2, 2.2))
  segments(-7, 0, 7, 0, col = "#777777", lwd = 4)
  x <- seq(-7, 7, length.out = 800)
  lines(x, sin(x), col = "#f28e2b", lwd = 18)
  cl <- c("#9ecae1", "#6fa3cc", "#4e79a7", "#33587c")
  for (i in 1:4) { y <- 0 * x; for (k in 0:(c(1, 2, 3, 5)[i] - 1)) y <- y + (-1)^k * x^(2 * k + 1) / factorial(2 * k + 1); y[abs(y) > 2.25] <- NA; lines(x, y, col = cl[i], lwd = 9) }
  points(0, 0, pch = 16, cex = 4.5, col = "#2f7d4f")
}

thumbs[["taylor-series-gaussian"]] <- function() {
  # e^(-x^2), εμβαδόν από 0 ως 1 και πολυώνυμα Maclaurin
  plot.new(); plot.window(c(-2.3, 2.3), c(-0.45, 1.15))
  u <- seq(0, 1, length.out = 100); polygon(c(0, u, 1), c(0, exp(-u^2), 0), col = "#f6c08a", border = NA)
  segments(-2.3, 0, 2.3, 0, col = "#777777", lwd = 4)
  x <- seq(-2.3, 2.3, length.out = 700)
  cl <- c("#9ecae1", "#6fa3cc", "#33587c")
  for (i in 1:3) { y <- 0 * x; for (k in 0:(c(2, 4, 9)[i] - 1)) y <- y + (-1)^k * x^(2 * k) / factorial(k); y[y > 1.17 | y < -0.47] <- NA; lines(x, y, col = cl[i], lwd = 8) }
  lines(x, exp(-x^2), col = "#f28e2b", lwd = 14)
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
