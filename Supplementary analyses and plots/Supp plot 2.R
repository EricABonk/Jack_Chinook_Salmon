library(ggplot2)

# Define the projection
projection <- data.frame(
  year = 2016:2120
)
14.65 + 0.1 * (2120- 2016)
projection$prop_jacks <- 14.65 + 0.1 * (projection$year - 2016)
2120
# Plot
ggplot(projection, aes(x = year, y = prop_jacks)) +
  geom_line(linewidth = 1, colour = "black") +
  geom_hline(yintercept = 25, linetype = "dashed",
             colour = "red") +
  geom_point(
    data = data.frame(year = 2016, prop_jacks = 14.65),
    aes(x = year, y = prop_jacks),
    size = 3
  ) +
  annotate(
    "text", x = 2065, y = 25.7,
    label = "25% Jack Proportion",
    colour = "red", hjust = 0
  ) +
  annotate(
    "text", x = 2016, y = 13.8,
    label = "2016: 14.65%",
    hjust = 0
  ) +
  annotate(
    "text", x = 2119, y = 23.5,
    label = "104 Year Difference",
    hjust = 1, 
    vjust=-6
  ) +
  scale_x_continuous(
    breaks = seq(2000, 2120, by = 20)
  ) +
  scale_y_continuous(
    breaks = seq(10, 30, by = 5),
    labels = function(x) paste0(x, "%")
  ) +
  coord_cartesian(ylim = c(10, 30)) +
  labs(
    x = "Year",
    y = "Jack proportion (%)"
  ) +
  theme_classic(base_size = 12)


library(ggplot2)
library(patchwork)

set.seed(123)

# Simulated data
dat <- data.frame(
  Age = rnorm(1000, mean = 4, sd = 1),
  Abundance = rlnorm(1000, meanlog = 2, sdlog = 1)
)

# Normal distribution: Age
P1<-ggplot(dat, aes(x = Age)) +
  
  stat_function(
    fun = dnorm,
    args = list(mean = 4, sd = 1),
    linewidth = 1,
    color = "black"
  ) +
  labs(
    x = "Age",
    y = "Abundance"
  )+
  
  
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.y = element_blank())+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=0,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))

# Right-skewed distribution: Abundance
P2<-ggplot(dat, aes(x = Age)) +
  
  stat_function(
    fun = dlnorm,
    args = list(
      meanlog = mean(log(dat$Abundance)*.6 -.5, na.rm = TRUE),
      sdlog = sd(log(dat$Abundance)*.6, na.rm = TRUE) 
    ),
    linewidth = 1,
    color = "black"
  ) +
  labs(
    x = "Age",
    y = "Abundance"
  ) +

  theme_classic() +
  theme(
    axis.text.x = element_text(size = 7, face = "bold"),
    axis.text.y = element_text(size = 7, face = "bold"),
    axis.title = element_text(size = 7, face = "bold")
  )+
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=0,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))



# Display side by side
P1 + P2
