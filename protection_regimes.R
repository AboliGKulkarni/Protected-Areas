library(vegan)
library(ggplot2)
library(ggrepel)
library(dplyr)

# Fig 2
df = read.csv("Forest_abundance.csv", header = TRUE)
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
###########################################################################
# Load data for Fig. 5 and Fig 6
girth_data<-read.csv(file='GBH_density_basa_area.csv', header = T)

#Fig.5
girth_data %>% 
  filter(GBH_class %in% c(3060,6190,91120,121150,151180,181500)) %>%
  filter(Regimes != 'Oceania') %>%
  ggplot(aes(x=factor(GBH_class),y=Individuals, fill=Regimes)) +
  geom_boxplot() +
  geom_jitter(width=0.1,alpha=0.2) +
  xlab("GBH classes")+ 
  facet_wrap(~Regimes,ncol = 4) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
###########################################################################

#Fig 6
girth_data %>% 
  filter(GBH_class %in% c(3060,6190,91120,121150,151180,181500)) %>%
  filter(Regimes != 'Oceania') %>%
  ggplot(aes(x=factor(GBH_class),y=Basal_area, fill=Regimes)) +
  geom_boxplot() +
  geom_jitter(width=0.1,alpha=0.2) +
  xlab("GBH classes")+ 
  facet_wrap(~Regimes,ncol = 4) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



