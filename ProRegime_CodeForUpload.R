setwd("/home/aboli/MEGA/Aboli Publications/Protection regimes/Revision")

library(ggplot2)
library(patchwork)
library(dplyr)
library(lmPerm)
library(dplyr)
library(purrr)
library(readr)
library(tibble)

# Fig 2
abundace = read.csv("Forest_abundance.csv", header = TRUE)
forest_abun<-df[, -(1:2)]
m_com = as.matrix(forest_abun)
set.seed(123)
nmds = metaMDS(m_com, distance = "bray",k=3, trymax = 100)
nmds
data.scores = as.data.frame(scores(nmds)$sites)
data.scores$Pro_regime = df$Pro_regime

# flip NMDS2 to reproduce the plot
data.scores$NMDS2 = -data.scores$NMDS2


gg = ggplot(data = data.scores, aes(x = NMDS1, y = NMDS2)) + 
  geom_point(data = data.scores, aes(color= df$Pro_regime),size = 3, alpha = 0.8)+
  geom_text_repel(aes(label=df$Sites,color= df$Pro_regime))+
  scale_colour_manual(values = c("black", "forestgreen", 'red', 'blue')) + 
  theme(axis.title = element_text(size = 12, face = "bold", colour = "black",family = "arial"), 
        panel.background = element_blank(), panel.border = element_rect(fill = NA, colour = "black"), 
        axis.ticks = element_blank(), axis.text = element_blank(), legend.key = element_blank(), 
        legend.title = element_text(size = 12, face = "bold", colour = "black",family = "arial"), 
        legend.text = element_text(size = 12,family = "arial")) +
  labs(colour = "Pro_regime") +
  stat_ellipse(aes(color = df$Pro_regime))

gg
###########################################################################################
#Figure 3

data= read.csv("Pro_regime_data.csv")

# Set regime order
data$Regime <- factor(data$Regime, levels = c("PA", "PV", "RF", "SG"))

# CDI
CDI= ggplot(data, aes(Regime, CDI, fill = Regime)) +
  geom_boxplot() +
  labs(y = "CDI", title = "CDI") +
  theme_classic() +
  theme(legend.position = "none")

# Richness
Richness <- ggplot(data, aes(Regime, Richness, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Richness", title = "Richness") +
  theme_classic() +
  theme(legend.position = "none")

# Shannon diversity
Shannon= ggplot(data, aes(Regime, Shannon, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Shannon", title = "Shannon") +
  theme_classic() +
  theme(legend.position = "none")

# Deciduous(%)
Deciduous= ggplot(data, aes(Regime, Deciduous, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Deciduous", title = "Deciduous(%)") +
  theme_classic() +
  theme(legend.position = "none")

# Evergreen(%)
Evergreen= ggplot(data, aes(Regime, Evergreen, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Evergreen", title = "Evergreen(%)") +
  theme_classic() +
  theme(legend.position = "none")

# Autochory(%)
Autochory= ggplot(data, aes(Regime, Autochory, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Autochory (%)", title = "Autochory(%)") +
  theme_classic() +
  theme(legend.position = "none")

# Anemochory(%)
Anemochory= ggplot(data, aes(Regime, Anemochory, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Anemochory", title = "Anemochory(%)") +
  theme_classic() +
  theme(legend.position = "none")

# Zoochory(%)
Zoochory= ggplot(data, aes(Regime, Zoochory, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Zoochory", title = "Zoochory(%)") +
  theme_classic() +
  theme(legend.position = "none")

# Combine panels
final_plot <- (CDI | Richness | Shannon) /
  (Deciduous | Evergreen) /
  (Autochory | Anemochory | Zoochory)

# Display plot
final_plot

###########################################################################################

#Figure 4
# Tree density
Tr_density= ggplot(data, aes(Regime, Anemochory, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Tree_density", title = "Tree density") +
  theme_classic() +
  theme(legend.position = "none")

# Basal_Area
Basal_Area= ggplot(data, aes(Regime, Zoochory, fill = Regime)) +
  geom_boxplot() +
  labs(y = "Basal_Area", title = "Basal Area") +
  theme_classic() +
  theme(legend.position = "none")

# Combine panels
final_plot <- (Tr_density | Basal_Area)

# Display plot
final_plot

########################################################################################

# Load data for Fig. 5 and Fig 6
girth_data<-read.csv(file='GBH_density_basa_area.csv', header = T)

#Fig.5

# Recode GBH classes
girth_data$GBH_class <- dplyr::recode(
  girth_data$GBH_class,
  "3060"   = "30-60",
  "6090"   = "61-90",
  "91120"  = "91-120",
  "121150" = "121-150",
  "151180" = "151-180",
  "181500" = "181-500"
)

# Make GBH_class an ordered factor
girth_data$GBH_class <- factor(
  girth_data$GBH_class,
  levels = c("30-60", "61-90", "91-120", "121-150", "151-180", "181-500"),
  ordered = TRUE
)

# Boxplot
girth_data %>% 
  filter(!Regimes %in% "Oceania") %>%
  ggplot(aes(x = GBH_class, y = Individuals, fill = Regimes)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.2, size = 1) +
  xlab("GBH classes (cm)") +
  ylab("Number of individuals") +
  facet_wrap(~Regimes, ncol = 4) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )

###########################################################################

#Fig 6
# Recode GBH classes
girth_data$GBH_class <- dplyr::recode(
  girth_data$GBH_class,
  "3060"   = "30-60",
  "6090"   = "61-90",
  "91120"  = "91-120",
  "121150" = "121-150",
  "151180" = "151-180",
  "181500" = "181-500"
)

# Make GBH_class an ordered factor
girth_data$GBH_class <- factor(
  girth_data$GBH_class,
  levels = c("30-60", "61-90", "91-120", "121-150", "151-180", "181-500"),
  ordered = TRUE
)
# Boxplot
girth_data %>% 
  filter(!Regimes %in% "Oceania") %>%
  ggplot(aes(x = GBH_class, y = Basal_area, fill = Regimes)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.15, alpha = 0.2, size = 1) +
  xlab("GBH classes (cm)") +
  ylab("Number of individuals") +
  facet_wrap(~Regimes, ncol = 4) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )
######################################################################################
# Permanova and ANOSIM

df <- read_csv("Pro_regime_data.csv") %>%
  mutate(Regime = factor(Regimes))

vars <- c("Richness","Shannon","Beta","Tree_density","Basal_Area",
          "EG_percent","Deciduous","EN_percent","AT_percent","AN_percent","ZO_percent", "CDI")

perm_anova_lmPerm <- function(v, data, Ca = 9999) {
  dd  <- data %>% select(Regime, all_of(v)) %>% na.omit()
  fml <- as.formula(paste0(v, " ~ Regime"))
  fit <- aovp(fml, data = dd, perm = "Prob", Ca = Ca)  # "Prob" => permutation p-values
  # extract table (first row corresponds to Regime effect)
  tab <- summary(fit)[[1]]
  # columns usually: Df, Sum Sq, Mean Sq, F value, Pr(Prob)
  tibble(
    variable = v,
    df_effect = tab["Regime","Df"],
    SS_effect = tab["Regime","Sum Sq"],
    MS_effect = tab["Regime","Mean Sq"],
    F_perm = tab["Regime","F value"],
    p_perm = tab["Regime","Pr(Prob)"],
    n = nrow(dd)
  )
}

set.seed(42)
results_lmPerm <- map_dfr(vars, perm_anova_lmPerm, data = df, Ca = 9999)
results_lmPerm %>% mutate(p_adj_BH = p.adjust(p_perm, method = "BH"))

library(RVAideMemoire)

pairwise.perm.t.test(df$Richness, df$Regime, nperm = 9999, p.method = "BH")
pairwise.perm.t.test(df$Tree_density, df$Regime, nperm = 9999, p.method = "BH")
pairwise.perm.t.test(df$Basal_Area, df$Regime, nperm = 9999, p.method = "BH")
pairwise.perm.t.test(df$ZO_percent, df$Regime, nperm = 9999, p.method = "BH")

##### ANOSIM
# install.packages(c("vegan","readr","dplyr","tidyr","stringr"))
library(vegan)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)

# 1) Load
df <- read_csv("Pro_regime_data.csv")

# 2) Grouping factor
stopifnot("Regimes" %in% names(df))
grp <- factor(df$Regimes)

# 3) Build a clean community matrix (species only, numeric)
#    - remove obvious metadata columns (tweak this list for your file)
meta_cols <- c("Regime","Site","SiteID","Transect","Latitude","Longitude","Lat","Lon",
               "Richness","Shannon","Beta","Tree_density","Basal_Area","EG_percent",
               "Deciduous","EN_percent","AT_percent","AN_percent","ZO_percent","CDI")

species_raw <- df %>% select(-any_of(meta_cols))

# If any species columns were read as character, coerce safely to numeric
species_num <- species_raw %>%
  mutate(across(everything(), ~ suppressWarnings(as.numeric(.))))

# Identify and drop columns that are still non-numeric or entirely NA/zero
non_numeric_cols <- names(species_num)[!sapply(species_num, is.numeric)]
if (length(non_numeric_cols)) {
  message("Dropping non-numeric columns: ", paste(non_numeric_cols, collapse = ", "))
}
species_num <- species_num %>% select(where(is.numeric))

all_zero_cols <- names(species_num)[sapply(species_num, function(x) all(is.na(x) | x == 0))]
if (length(all_zero_cols)) {
  message("Dropping all-zero/NA columns: ", paste(all_zero_cols, collapse = ", "))
}
comm <- species_num %>% select(-any_of(all_zero_cols)) %>% replace_na(list())

# Final sanity checks
stopifnot(nrow(comm) == length(grp))
stopifnot(all(sapply(comm, is.numeric)))
stopifnot(ncol(comm) > 1)

# 4) Transform & distance
# Hellinger transform is a good default for abundance data
comm_hell <- decostand(comm, method = "hellinger")
D_bray    <- vegdist(comm_hell, method = "bray")

# 5) ANOSIM
set.seed(42)
anos <- anosim(D_bray, grp, permutations = 9999)
print(anos)
summary(anos)
plot(anos)

cat(sprintf("ANOSIM: R = %.3f, p = %.5f (Bray–Curtis, 9,999 perms)\n",
            anos$statistic, anos$signif))

# 6) Check multivariate dispersions (important caveat for ANOSIM/ADONIS)
bd <- betadisper(D_bray, grp)
permd <- permutest(bd, permutations = 9999)
print(permd)
# If significant, note unequal dispersion when interpreting ANOSIM.

# 7) Pairwise ANOSIM (recompute distance per subset — correct approach)
pairwise_anosim <- function(comm_transformed, groups, method = "bray", nperm = 9999) {
  groups <- droplevels(groups)
  lev <- levels(groups)
  out <- lapply(seq_along(lev)[-length(lev)], function(i){
    lapply((i+1):length(lev), function(j){
      keep <- groups %in% c(lev[i], lev[j])
      ct   <- comm_transformed[keep, , drop = FALSE]
      gg   <- droplevels(groups[keep])
      D    <- vegdist(ct, method = method)
      a    <- anosim(D, gg, permutations = nperm)
      data.frame(group1 = lev[i], group2 = lev[j],
                 R = unname(a$statistic), p = unname(a$signif),
                 stringsAsFactors = FALSE)
    }) |> bind_rows()
  }) |> bind_rows()
  out[order(out$p),]
}

pw <- pairwise_anosim(comm_hell, grp, method = "bray", nperm = 9999)
pw