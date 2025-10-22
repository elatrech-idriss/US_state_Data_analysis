# Reading in and manipulating data
data(state)
ls()
state.x77
state.abb
state.region

str(state.x77)
tem <- data.frame(state.x77)
str(tem)

sta <- cbind(state.abb, tem, state.region)
str(sta)
attach(sta)
Population
head(sta)
head(sta, 10)
tail(sta)
tail(sta, 10)

sta[c(1, 2, 35, 42), ]
sta[3, 10]
sta[2:13, 1:4]

mean(sta$Population)
sd(sta$Population)
var(sta$Population)
summary(sta$Population)
length(sta$Population)
min(sta$Population)
max(sta$Population)

which.max(Population)
sta[5, ]
which.min(Murder)
sta[34, 1]

colnames(sta)[1] <- "State"               
colnames(sta)[10] <- "Region"

# --- AJOUT : dossier de sortie ---
output_dir <- "Résult"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# --- AFFICHAGE EXTERNE STABLE (Windows) ---
graphics.off()
options(device = "windows")        # Afficher dans une fenêtre externe par défaut
# ------------------------------------------

# Describing and Visualizing data
summary(sta)
table(sta$Region)
sort(table(sta$Region), decreasing = TRUE)

# ----- Histogram + QQ plot (fenêtre dédiée)
windows(record = TRUE)
hist(sta$Population, main = "histogram for the variable population", col ="gray", xlab = "population")
dev.copy(png, file = file.path(output_dir, "population_hist.png"), width = 1200, height = 900, res = 150); dev.off()

qqnorm(sta$Population, main = "qqplot")
qqline(sta$Population) 
dev.copy(png, file = file.path(output_dir, "population_qqplot.png"), width = 1200, height = 900, res = 150); dev.off()
shapiro.test(sta$Population)

# ----- Grille 4x4 (fenêtre dédiée)
a <- colnames(sta)[2:9]
windows(record = TRUE)
par(mfrow = c(4, 4))
for (i in 1:length(a)){ 
  sub = sta[a[i]][,1]
  hist(sub, main = paste("Hist. of", a[i], sep = " "), xlab = a[i])
  qqnorm(sub, main = paste("Q-Q Plot of", a[i], sep = " "))
  qqline(sub)
  if (i == 1) {
    s.t <- shapiro.test(sub)
  } else {
    s.t <- rbind(s.t, shapiro.test(sub))
  }
}
dev.copy(png, file = file.path(output_dir, "grid_hist_qq_4x4.png"), width = 1600, height = 1600, res = 150); dev.off()

par(mfrow = c(1, 1))  # <<< très important pour les plots suivants
s.t <- s.t[, 1:2]
s.t <- cbind(a, s.t)
s.t

# ----- Barplot catégories (fenêtre dédiée)
counts <- sort(table(sta$Region), decreasing = TRUE)
percentages <- 100 * counts / length(sta$Region)
windows(record = TRUE)
barplot(percentages, ylab = "Percentage", col = "lightblue") 
text(x = seq(0.7, 5, 1.2), 2, paste("n=", counts))
dev.copy(png, file = file.path(output_dir, "regions_percentage_barplot.png"), width = 1200, height = 900, res = 150); dev.off()

# ----- Lollipop ggplot (fenêtre dédiée)
library(ggplot2)
windows(record = TRUE)
p_lollipop <- ggplot(sta, aes(x = State, y = Population)) +
  geom_point(size = 3, color = "red") + 
  geom_segment(aes(x = State, xend = State, y = 0, yend = Population)) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
print(p_lollipop)
ggsave(file.path(output_dir, "lollipop_population.png"), p_lollipop, width = 10, height = 6, dpi = 150)

# ----- Carte choroplèthe USA (fenêtre dédiée)
library(maps)
library(ggplot2)
sta$region <- tolower(state.name)
states <- map_data("state")
map <- merge(states, sta, by = "region", all.x = TRUE)
map <- map[order(map$order), ]
windows(record = TRUE)
p_map <- ggplot(map, aes(x = long, y = lat, group = group)) +  
  geom_polygon(aes(fill = Murder)) +   
  geom_path() + 
  scale_fill_gradientn(colours = rev(heat.colors(10))) +
  coord_map() +
  labs(x = "Longitude", y = "Latitude") +
  guides(fill = guide_legend(title = "Murder Rate"))
print(p_map)
ggsave(file.path(output_dir, "us_choropleth_murder.png"), p_map, width = 10, height = 6, dpi = 150)

# ----- Corrélation (fenêtre dédiée)
st <- sta[, 2:9]
library(ellipse) 
library(corrplot)
corMatrix <- cor(as.matrix(st))
col <- colorRampPalette(c("red", "yellow", "blue"))
windows(record = TRUE)
corrplot.mixed(corMatrix, order = "AOE", lower = "number", lower.col = "black", 
               number.cex = .8, upper = "ellipse",  upper.col = col(10), 
               diag = "u", tl.pos = "lt", tl.col = "black")
dev.copy(png, file = file.path(output_dir, "correlation_mixed.png"), width = 1400, height = 1400, res = 150); dev.off()

# ----- Boxplot densité (fenêtre dédiée)
tem$Density <- tem$Population * 1000 / tem$Area 
windows(record = TRUE)
boxplot(tem$Density ~ sta$Region, xlab = "Region", ylab = "Population Density")
dev.copy(png, file = file.path(output_dir, "density_boxplot_by_region.png"), width = 1200, height = 900, res = 150); dev.off()

# ----- Scatter + lissage (fenêtre dédiée)
library(dplyr)
sta.income <- sta %>% mutate(IncomeType = factor(ifelse(Income < 3500, "Under3500",  
                                                        ifelse(Income < 4000 & Income >= 3500, "3500-4000",
                                                               ifelse(Income < 4500 & Income >= 4000, "4000-4500",
                                                                      ifelse(Income < 5000 & Income >= 4500, "4500-5000", 
                                                                             "Above5000"))))))
windows(record = TRUE)
p_scatter1 <- ggplot(sta.income, aes(x = Murder, y = Life.Exp)) + 
  geom_point(aes(shape = IncomeType, color = Region, size = HS.Grad)) + 
  geom_smooth(method = "lm", formula = y ~ x)
print(p_scatter1)
ggsave(file.path(output_dir, "murder_lifeexp_income_region.png"), p_scatter1, width = 10, height = 6, dpi = 150)

# ----- Scatter illiteracy vs murder (fenêtre dédiée)
windows(record = TRUE)
p_scatter2 <- ggplot(sta, aes(x = Illiteracy, y = Murder)) + 
  geom_point(aes(size = tem$Density, color = state.region)) + 
  geom_smooth(method = "lm", formula = y ~ x)
print(p_scatter2)
ggsave(file.path(output_dir, "illiteracy_murder_density_region.png"), p_scatter2, width = 10, height = 6, dpi = 150)
