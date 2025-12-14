

packages <- c("rvest", "dplyr", "ggplot2", "tidyr","httr")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}


url<-"https://pl.wikipedia.org/wiki/Wojew%C3%B3dztwo_lubelskie"
resp<-GET(url)
page<-read_html(url)
str(page)

tables<- page %>% html_nodes("table") %>% html_table(fill=TRUE)
print(tables[[10]],n=Inf)
cities<-tables[[10]] %>%
  mutate(
    City = as.character(gsub(" ", "", `Miasto`)),
    Population = as.numeric(gsub(" ", "", `Ludność(30 czerwca 2020)`)),
    Area = as.numeric(gsub(",", ".", `Powierzchnia[km²]`)),
    Population_Density = as.numeric(gsub(",", ".", `Gęstość zaludnienia[os./km²]`))
  )


ggplot(cities, aes(x = Area, y = Population)) +
  geom_point(color = "purple", size = 3) +
  labs(
    title = "Population vs. Area",
    x = "Area [km²]",
    y = "Population"
  )



model <- lm(log(Population) ~ log(Area), data = cities)
summary(model)





ggplot(cities, aes(x = Area, y = Population)) +
  geom_point(color = "purple", size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "black", formula = y ~ x) +
  scale_x_log10() +
  scale_y_log10() +
  labs(
    title = "Log-Log Regression: Population vs. Area",
    x = "Area [km²] (log scale)",
    y = "Population (log scale)"
  )












