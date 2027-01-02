p <- 0.8
p / (1 - p)  # richtig
p / 1 - p    # falsch: rechnet (p / 1) - p

exp(0.7)           # gerundet, genauer: 2.01
exp(1 + 0.7)
exp(1) * exp(0.7)  # dasselbe

log(4)          # natürlicher Logarithmus
log(8, base = 2)
exp(log(4))     # exp() und log() heben sich auf

pr_m <- c(0.6, 0.1, 0.3)
pr_s_m <- c(0.05, 0.02, 0.04)
sum(pr_m * pr_s_m)

log(0.05) / log(5 / 6)  # gerundet, genauer: 16.4
(5 / 6)^c(16, 17)  # Probe: 16 Würfe reichen nicht, 17 schon
