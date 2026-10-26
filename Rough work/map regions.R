library(RgoogleMaps)  
library(ggmap)

base = get_map(location=c(-140,40,-110,60),zoom=8, maptype="stamen_terrain") # Get base map
map1 = ggmap(base)
x<-Map_with_groups
#Map with squares behind points
x<-x %>% filter(Location  %in% dat12$location)
sites <- x %>% filter(!Location  %in% c( "Entry"))
sites <- x %>% filter(!Location  %in% c( "Entry"))
map2 <- map1 +  
 
   geom_point(data = sites, aes(y = Lat, x = Lon, fill = as.factor(Group)), color="black",alpha=0.5, size=8, shape=21, show.legend = FALSE)+
  geom_point(data = sites, aes(y = Lat, x = Lon, fill = as.factor(Group)),alpha=0.5, size=8, shape=21,stroke=NA, show.legend = FALSE)+
  geom_point(data = sites, aes(y = Lat, x = Lon, color = Location, group = as.factor(Group)),color="black", size=2.5) +
  geom_point(data = sites, aes(y = Lat, x = Lon, color = Location, group = as.factor(Group)),size=2) +

  
  labs(y = "Latitude (°)", x = "Longitude (°)") +
  theme_bw()  +
  guides(color = guide_legend(title = "Location", ncol = 1))+
  labs(y="Latitude (\u00B0)", x="Longitude (\u00B0)") +
  theme_bw() + theme(legend.position="right", axis.text = element_text(size = rel(0.75)), legend.key = element_rect(colour = "white"), axis.text.x = element_text(angle=45, vjust=0.5))+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 1))+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
map2



x<-Map_with_groups
# Make final map
sites <- x %>% filter(!Location  %in% c( "Entry"))
map2 <- map1 +  
  geom_point(data = sites, aes(y = Lat, x = Lon, color = Location, group = as.factor(Group)),size=2) +
  geom_mark_ellipse(data = x, aes(y = Lat, x = Lon, fill = as.factor(Group), alpha=0.5),expand = unit(2, "mm"), show.legend = FALSE) +
  labs(y = "Latitude (°)", x = "Longitude (°)") +
  theme_bw()  +
  guides(color = guide_legend(title = "Location", ncol = 1))+
  labs(y="Latitude (\u00B0)", x="Longitude (\u00B0)") +
  theme_bw() + theme(legend.position="right", axis.text = element_text(size = rel(0.75)), legend.key = element_rect(colour = "white"), axis.text.x = element_text(angle=45, vjust=0.5))+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 1))+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
map2

library(ggforce)
?geom_mark_ellipse()
geom_mark_hull()

register_stadiamaps("7553dafa-48e9-487d-967a-24bd2688b865", write = FALSE)

###-----
 