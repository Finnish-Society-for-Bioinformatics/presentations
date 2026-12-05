# Bioconductor growth figures for slides/finnish-bioconductor-community.qmd.
# Reads the cached Bioconductor statistics of the presentations repo and writes PNGs to assets/.
# Usage: Rscript scripts/bioc-growth.R [path/to/presentations/cache/data]
library(ggplot2)
library(scales)

args <- commandArgs(trailingOnly = TRUE)
cache <- if (length(args)) args[1] else "../presentations/cache/data"

blue <- "#1a81c2"; green <- "#87b13f"; ink <- "#002F6C"
theme_slide <- theme_minimal(base_size = 26) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        axis.title = element_blank(), plot.margin = margin(20, 20, 10, 10))

# Software packages with at least one download in the year
x <- readRDS(file.path(cache, "bioc-download-stats.rds"))
s <- x[x$pkgType == "software" & x$Nb_of_downloads > 0, ]
pk <- data.frame(Year = 2009:2026)
pk$N <- sapply(pk$Year, function(y) length(unique(s$Package[s$Year == y])))

p1 <- ggplot(pk, aes(Year, N)) +
  geom_col(fill = blue, width = 0.75) +
  geom_text(data = pk[pk$Year %in% c(2009, 2026), ], aes(label = comma(N)),
            vjust = -0.4, size = 9, colour = ink, fontface = "bold") +
  scale_x_continuous(breaks = seq(2010, 2026, 4)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12)), labels = comma) +
  theme_slide
ggsave("assets/bioc-growth-packages.png", p1, width = 10, height = 5.2, dpi = 150, bg = "white")

# Downloads per year (2026 is incomplete: January-November)
dl <- do.call(rbind, lapply(2009:2026, function(y) {
  d <- readRDS(file.path(cache, sprintf("bioconductor.org-packages-stats-bioc-bioc_%d_stats.tab.rds", y)))
  a <- d[d$Month == "all", ]
  data.frame(Year = y, Downloads = a$Nb_of_downloads / 1e6)
}))
dl$Partial <- dl$Year == 2026
p2 <- ggplot(dl, aes(Year, Downloads, fill = Partial)) +
  geom_col(width = 0.75) +
  geom_text(data = dl[dl$Year %in% c(2009, 2026), ],
            aes(label = paste0(round(Downloads, 1), "M")),
            vjust = -0.4, size = 9, colour = ink, fontface = "bold") +
  scale_fill_manual(values = c(`FALSE` = green, `TRUE` = "#b9d58a"), guide = "none") +
  scale_x_continuous(breaks = seq(2010, 2026, 4)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  theme_slide
ggsave("assets/bioc-growth-downloads.png", p2, width = 10, height = 5.2, dpi = 150, bg = "white")
print(pk[pk$Year %in% c(2009, 2026), ]); print(dl[dl$Year %in% c(2009, 2025, 2026), ])
