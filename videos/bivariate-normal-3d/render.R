# Erzeugt img/bivariate-normal-3d.mp4 (+ Standbild) : rotierende 3D-Dichte der
# gemeinsamen Post-Verteilung von mu und sigma (Kung-Modell, Kap. 0800).
# Einmalig ausfuehren (braucht rgl mit OpenGL + Display, ffmpeg):
#   Rscript videos/bivariate-normal-3d/render.R
# Das Buch bindet nur die fertigen Dateien in img/ ein.
library(rgl)
source("_common.R")  # Grautoene (dunkelgrau, mittelgrau, hellgrau, ...)

# --- Parameter: bivariate Normalnaeherung der Post-Verteilung ---------------
kung <- read.csv(paste0("https://raw.githubusercontent.com/sebastiansauer/Lehre/",
                        "main/data/Howell1a.csv"))
h <- kung$height[kung$age >= 18]
n <- length(h)
m_mu <- mean(h); s_mu <- sd(h) / sqrt(n)
m_sg <- sd(h);   s_sg <- sd(h) / sqrt(2 * n)
rho  <- 0  # mu und sigma sind in diesem Modell praktisch unkorreliert

dbvn <- function(x, y) {
  zx <- (x - m_mu) / s_mu; zy <- (y - m_sg) / s_sg
  exp(-(zx^2 - 2 * rho * zx * zy + zy^2) / (2 * (1 - rho^2))) /
    (2 * pi * s_mu * s_sg * sqrt(1 - rho^2))
}

k <- 3.4
x <- seq(m_mu - k * s_mu, m_mu + k * s_mu, length.out = 260)
y <- seq(m_sg - k * s_sg, m_sg + k * s_sg, length.out = 260)
z <- outer(x, y, dbvn)

# --- Szene ------------------------------------------------------------------
# rgl: y ist die Hoehe -> Koordinaten als (x, hoehe, y) uebergeben
W <- 1400; H <- 1000
open3d(useNULL = FALSE, windowRect = c(0, 0, W, H) + 100,
       antialias = 8)
bg3d("white")
u <- (x - m_mu) / s_mu / k          # -1 ... 1
v <- (y - m_sg) / s_sg / k
zs <- z / max(z) * 0.7              # Hoehe normiert
# Hoehe -> Grau (dunkel = hohe Dichte); helles Ende nicht ganz weiss
pal <- colorRampPalette(c(gitterfarbe, mittelgrau, fast_schwarz))(100)
idx <- pmax(1, pmin(100, ceiling(100 * (zs / max(zs))^0.8)))
# Flaeche am Fuss abschneiden (NA = Loch), damit die Hoehenlinien am Boden sichtbar sind
zs_na <- zs; zs_na[zs < 0.03 * max(zs)] <- NA
surface3d(u, zs_na, v, color = pal[idx], smooth = TRUE, lit = FALSE,
          front = "fill", back = "fill")
# feines Gitternetz auf der Flaeche
sx <- seq(1, length(x), by = 16)
for (i in sx) { lines3d(u[i], zs_na[i, ] + 0.003, v, color = "white", alpha = 0.5, lwd = 1)
                lines3d(u, zs_na[, i] + 0.003, v[i], color = "white", alpha = 0.5, lwd = 1) }
# Boden unterhalb der Flaeche: Rahmen, Gitter und Hoehenlinien als Projektion
fl <- -0.42
quads3d(c(-1, 1, 1, -1), rep(fl, 4), c(-1, -1, 1, 1), color = "grey94", lit = FALSE)
lines3d(c(-1, 1, 1, -1, -1), rep(fl + 0.002, 5), c(-1, -1, 1, 1, -1), color = mittelgrau, lwd = 2)
cl <- contourLines(x, y, z, levels = max(z) * c(.1, .25, .4, .55, .7, .85))
for (l in cl) lines3d((l$x - m_mu) / s_mu / k, fl + 0.004, (l$y - m_sg) / s_sg / k,
                      color = dunkelgrau, lwd = 2.5)
text3d(0, fl, -1.22, "μ", color = dunkelgrau, cex = 2.4)
text3d(-1.22, fl, 0, "σ", color = dunkelgrau, cex = 2.4)
text3d(0, 0.9, 0, "Dichte", color = dunkelgrau, cex = 2)
aspect3d(1, 0.8, 1)
clear3d("lights")
light3d(theta = 0, phi = 0, viewpoint.rel = TRUE, ambient = "grey30", diffuse = "white", specular = "black")
light3d(theta = 40, phi = 50, viewpoint.rel = TRUE, ambient = "black", diffuse = "grey50", specular = "black")

# --- Frames -----------------------------------------------------------------
fps <- 30; dauer <- as.numeric(Sys.getenv("DAUER", 12)); nf <- fps * dauer
dir_f <- file.path(tempdir(), "frames"); dir.create(dir_f)
phi <- 30  # Elevation
for (i in seq_len(nf)) {
  theta <- as.numeric(Sys.getenv("THETA0", 0)) + 360 * (i - 1) / nf
  view3d(theta = theta, phi = phi, fov = 30, zoom = 1.0)
  snapshot3d(file.path(dir_f, sprintf("f%04d.png", i)), webshot = FALSE)
}
rgl::close3d()

# --- MP4 + Standbild --------------------------------------------------------
out <- "img/bivariate-normal-3d.mp4"
system2(if (nzchar(Sys.which("ffmpeg"))) "ffmpeg" else path.expand("~/.local/bin/ffmpeg"), c("-y", "-framerate", fps, "-i", shQuote(file.path(dir_f, "f%04d.png")),
  "-vf", shQuote("crop=1000:800:200:190"), "-c:v", "libx264", "-crf", 18, "-pix_fmt", "yuv420p", "-movflags", "+faststart",
  shQuote(out)))
magick::image_read(file.path(dir_f, "f0001.png")) |>
  magick::image_crop("1000x800+200+190") |>
  magick::image_write("img/bivariate-normal-3d-poster.png")
