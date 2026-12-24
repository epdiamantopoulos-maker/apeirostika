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
