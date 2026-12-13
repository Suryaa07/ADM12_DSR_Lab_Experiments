install.packages(c("gapminder", "ggplot2",
                   "patchwork", "knitr", "rmarkdown"))


library(gapminder)
library(ggplot2)
library(patchwork)
library(rmarkdown)

dir.create("reports",showWarnings=FALSE)

for(c in levels(gapminder$continent)) {
  render("Gapminder Report.Rmd",
         params=list(continent=c),
         output_file=paste0(c,".html"),
         output_dir="reportsnew")
}
# Save presentation-ready graph
p <- ggplot(gapminder, aes(gdpPercap, lifeExp)) +
  geom_point(aes(size=pop, colour=continent)) +
  scale_x_log10() + facet_wrap(~year) +
  theme_minimal()

ggsave("bubble_chart.png", p,
       width=13.33, height=7.5, dpi=150)

# Record R and package information
sink("session_info.txt")
sessionInfo()
sink()
