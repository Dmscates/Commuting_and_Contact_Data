#Estonia Paper

library(xml2)
library(XML)
library(tidyverse)
library(data.table)
library(foreign)
library(sf)
library(sfdep)
library(sfdep)
library(SDPDmod)
library(stringr)
library(readxl)
library(plm)
library(spatialreg)
library(splm)
library(spdep)
library(estimatr)
library(stargazer)
library(RColorBrewer)
library(tmaptools)
library(jtools)
library(wordspace)
library(estimatr)
library(grf)
library(ivreg)
library(geoR)
library(dplyr)
library(igraph)
library(Matrix)
library(tidygraph)
library(ggraph)
library(openxlsx)
library(geosphere)
library(GGally)
library(network)
library(sna)
library(intergraph)
library(texreg)
library(modelsummary)
library(ggplot2)
library(patchwork)
library(broom)
library(webshot2)


rm(list = ls())


setwd("C:\\Users\\danie\\Dropbox\\QE Estonia")
load("RiigikoguDiD_Pub.Rdata")
load("RiigikoguPre_Pub.Rdata")



#Remove Tallinn as outlier
load("ODMun.Rdata")
ODMun2 <- ODMun
ODMun_NoTal <- ODMun2 %>% filter(ONIMI_start != c("Tallinn"))
ODMun_NoTal <- ODMun_NoTal %>% filter(ONIMI_end != c("Tallinn")) 

ODMun_NoTal$MoversShare <- ODMun_NoTal$RegularMovers/ODMun_NoTal$Population

#Make adjacency matrix as is not by share. Then once thats down, zero the diagonals, then normalize so each has weights equal to 1

#Then edgelist -> adjacency matrix
ODMunEL_NoTal <- graph_from_data_frame(ODMun_NoTal, directed = T)
ODMunMatrix_NoTal <- as_adjacency_matrix(ODMunEL_NoTal, attr = "RegularMovers")

#To matrix again
ODMunMatrix2_NoTal <- as.matrix(ODMunMatrix_NoTal)

#Zero diagonal 
diag(ODMunMatrix2_NoTal) <- 0
#Normalize to 1
ODMumMatrix3_NoTal <- normalize.rows(ODMunMatrix2_NoTal, method = "manhattan")
ODMunW_NoTal <- ODMumMatrix3_NoTal


#Step 8: Calculate lag
load("Riigikogu.RData")
load("Riigikogu_NPanel.RData")


Riigikogu_NoTal <- subset(Riigikogu_NPanel, Admin.Name != "Tallinn")
Riigikogu23_NoTal <- subset(Riigikogu_NoTal, Year == 2023)

ODMunList_NoTal<- mat2listw(ODMunW_NoTal, style = "M")
#LOAD 
Riigikogu23_NoTal$Refugees.Commute <- lag.listw(var = Riigikogu23_NoTal$Refugees, x = ODMunList_NoTal)

#Step 9: Merge into full data
Riigikogu_NPanel2_NoTal <- merge(Riigikogu_NoTal, subset(Riigikogu23_NoTal, select = c("Admin.Name", "Refugees.Commute")), all.x = T, all.y = F) 

#Step 10: 2 years
RiigikoguDiD_NoTal <- subset(Riigikogu_NPanel2_NoTal, Riigikogu_NPanel2_NoTal$Year != 2015)

#Pretrends dataset
RiigikoguPre_NoTal <- subset(Riigikogu_NPanel2_NoTal, Riigikogu_NPanel2_NoTal$Year != 2023)
RiigikoguPre_NoTal$Post <- RiigikoguPre_NoTal$Post + 1

#models

EKRE_DiD_NoTal <- lm_robust(EKRE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_NoTal)
summary(EKRE_DiD_NoTal)

EKRE_Pre_NoTal <- lm_robust(EKRE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_NoTal)
summary(EKRE_Pre_NoTal)

REF_DiD_NoTal <- lm_robust(REF ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_NoTal)
summary(REF_DiD_NoTal)

REF_Pre_NoTal <- lm_robust(REF ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_NoTal)
summary(REF_Pre_NoTal)

KESK_DiD_NoTal <- lm_robust(KESK ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_NoTal)
summary(KESK_DiD_NoTal)

KESK_Pre_NoTal <- lm_robust(KESK ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_NoTal)
summary(KESK_Pre_NoTal)

#Pop weights
TotalPop_NoTal <- sum(RiigikoguDiD_NoTal$Pop.Total)/2

RiigikoguDiD_NoTal$Pop.Weight <- RiigikoguDiD_NoTal$Pop.Total/TotalPop_NoTal
RiigikoguPre_NoTal$Pop.Weight <- RiigikoguPre_NoTal$Pop.Total/TotalPop_NoTal
sum(RiigikoguDiD_NoTal$Pop.Weight)

#models

EKRE_DiD_NoTalw <- lm_robust(EKRE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_NoTal, weights = Pop.Weight)
summary(EKRE_DiD_NoTalw)
hist(RiigikoguDiD_NoTal$Pop.Weight)

EKRE_Pre_NoTalw <- lm_robust(EKRE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_NoTal, weights = Pop.Weight)
summary(EKRE_Pre_NoTalw)

REF_DiD_NoTalw <- lm_robust(REF ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_NoTal, weights = Pop.Weight)
summary(REF_DiD_NoTalw)

REF_Pre_NoTalw <- lm_robust(REF ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_NoTal, weights = Pop.Weight)
summary(REF_Pre_NoTalw)

KESK_DiD_NoTalw <- lm_robust(KESK ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_NoTal, weights = Pop.Weight)
summary(KESK_DiD_NoTalw)

KESK_Pre_NoTalw <- lm_robust(KESK ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_NoTal, weights = Pop.Weight)
summary(KESK_Pre_NoTalw)

#Maps for visualization
#Prep work
shp_municipalities <- st_read(".\\omavalitsus_shp\\omavalitsus.shp")

ODMunGraph <- graph_from_adjacency_matrix(ODMunW, mode = "directed", weighted = T)

plot(shp_municipalities$geometry)



ODEdge <- as_data_frame(ODMunGraph, what="edges")
ODVert <- as_data_frame(ODMunGraph, what="vertices")


shp_municipalities$centroids <- st_centroid(shp_municipalities$geometry)
EestiCent <- st_coordinates(shp_municipalities$centroid)


ONIMI <- shp_municipalities$ONIMI
EestiCent <- cbind(EestiCent, ONIMI)
EestiCent <- as.data.frame(EestiCent)
EestiCent$X <- as.numeric(EestiCent$X)
EestiCent$Y <- as.numeric(EestiCent$Y)
EestiCent <- EestiCent %>%
  relocate(ONIMI, .before = X )


ODNet <- graph_from_data_frame(d = ODEdge, vertices = EestiCent, directed = T)


col.1 <- adjustcolor("orange red", alpha = .4)
col.2 <- adjustcolor("orange", alpha = .4)
edge.pal <- colorRampPalette(c(col.1, col.2), alpha = T)
edge.col <- edge.pal(100)

for(i in 1:nrow(ODEdge)) {
  node1 <- EestiCent[EestiCent$NamesEesti == ODEdge[i,]$from,]
  node2 <- EestiCent[EestiCent$NamesEesti == ODEdge[i,]$to,]
  edge.ind <- ODEdge$weight
  lines(x = c(node1[1,]$X, node2[1,]$X), y = c(node1[1,]$Y, node2[1,]$Y), col=edge.col[edge.ind])
}


ggplot() +
  geom_sf(data = shp_municipalities$geometry) 



#graphing
#Editing shp file.

Riigikogu23 <- RiigikoguDiD_Pub %>% filter(Year == 2023)

ODMunGraph2 <- tbl_graph(EestiCent, ODEdge, node_key = "ONIMI")


OD_coord_layout <- create_layout(graph = ODMunGraph2,
                                 layout = "manual",
                                 x = EestiCent$X,
                                 y = EestiCent$Y) 


#Commuter matrix map
ggraph(OD_coord_layout) +
  geom_sf(data = shp_municipalities$geometry) +
  geom_edge_fan(aes(colour = weight, alpha = weight)) +
  scale_edge_color_gradient(low = "#a9cce3", high = "#1b4f72", name ="Share of Commuters") +
  scale_edge_alpha(guide = "none") +
  theme(legend.position = "bottom") +
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tallinn",], aes(x = X, y = Y), colour = "red") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tallinn",], aes(label = ONIMI), nudge_y = 15000, nudge_x = -25000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tartu linn",], aes(x = X, y = Y), colour = "green",) + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tartu linn",], aes(label = "Tartu"), nudge_y =0 , nudge_x = 20000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Narva linn",], aes(x = X, y = Y), colour = "green") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Narva linn",], aes(label = "Narva"), nudge_y = -18000, nudge_x = 0, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Pärnu linn",], aes(x = X, y = Y), colour = "green") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Pärnu linn",], aes(label = "Pärnu"), nudge_y = 0 , nudge_x = -12000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Kohtla-Järve linn",], aes(x = X, y = Y), colour = "green") +
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Kohtla-Järve linn",], aes(label = "Kohtla-Järve"), nudge_y = 15000, nudge_x = 0, label.padding = unit(.1, "lines"))


#Commuter matrix map: Alutaguse only
ODEdgeSub <- subset(ODEdge, ODEdge$from == "Alutaguse vald")
ODMunGraphSub <- tbl_graph(EestiCent, ODEdgeSub, node_key = "ONIMI")

OD_coord_layout_Sub <- create_layout(graph = ODMunGraphSub,
                                     layout = "manual",
                                     x = EestiCent$X,
                                     y = EestiCent$Y) 

ggraph(OD_coord_layout_Sub) +
  geom_sf(data = shp_municipalities$geometry) +
  geom_edge_fan(aes(colour = weight)) +
  scale_edge_color_gradient(low = "#a9cce3", high = "#1b4f72", name ="Share of Commuters") +
  scale_edge_alpha(guide = "none") +
  theme(legend.position = "bottom") +
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tallinn",], aes(x = X, y = Y), colour = "red") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tallinn",], aes(label = ONIMI), nudge_y = 15000, nudge_x = -25000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tartu linn",], aes(x = X, y = Y), colour = "green",) + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tartu linn",], aes(label = "Tartu"), nudge_y =0 , nudge_x = 20000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Narva linn",], aes(x = X, y = Y), colour = "green") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Narva linn",], aes(label = "Narva"), nudge_y = -18000, nudge_x = 0, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Pärnu linn",], aes(x = X, y = Y), colour = "green") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Pärnu linn",], aes(label = "Pärnu"), nudge_y = 0 , nudge_x = -12000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Kohtla-Järve linn",], aes(x = X, y = Y), colour = "green") +
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Kohtla-Järve linn",], aes(label = "Kohtla-Järve"), nudge_y = 15000, nudge_x = 0, label.padding = unit(.1, "lines"))


#Plain Estonia map
Riigikogu23 <- subset(RiigikoguDiD_Pub, RiigikoguDiD_Pub$Year == 2023)

ggraph(OD_coord_layout) +
  geom_sf(data= Riigikogu23$geometry, aes(fill = as.factor(Riigikogu23$Linn))) +
  scale_fill_manual(values = c("lightblue2", "blueviolet")) +
  labs(fill = "Urban municipality")  +
  theme(legend.position = "bottom") +
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tallinn",], aes(x = X, y = Y), colour = "white") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tallinn",], aes(label = ONIMI), nudge_y = 15000, nudge_x = -25000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tartu linn",], aes(x = X, y = Y), colour = "white",) + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tartu linn",], aes(label = "Tartu"), nudge_y =0 , nudge_x = 20000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Narva linn",], aes(x = X, y = Y), colour = "white") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Narva linn",], aes(label = "Narva"), nudge_y = -18000, nudge_x = 0, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Pärnu linn",], aes(x = X, y = Y), colour = "white") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Pärnu linn",], aes(label = "Pärnu"), nudge_y = 0 , nudge_x = -12000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Kohtla-Järve linn",], aes(x = X, y = Y), colour = "white") +
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Kohtla-Järve linn",], aes(label = "Kohtla-Järve"), nudge_y = 15000, nudge_x = 0, label.padding = unit(.1, "lines"))

# ITPs.
ggraph(OD_coord_layout) +
  geom_sf(data= Riigikogu23$geometry, aes(fill = Riigikogu23$Refugees)) +
  scale_fill_gradient(low = "#acf1ab", high = "#083007", name = "Share of the population composed of Ukrainian Refugees", guide = guide_colorbar(title.position = "top")) +
  theme(legend.position = "bottom") +
  theme(legend.title.align = .5) +
  theme(legend.key.width = unit(2.5, "lines")) +
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tallinn",], aes(x = X, y = Y), colour = "white") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tallinn",], aes(label = ONIMI), nudge_y = 15000, nudge_x = -25000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tartu linn",], aes(x = X, y = Y), colour = "black",) + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tartu linn",], aes(label = "Tartu"), nudge_y =0 , nudge_x = 20000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Narva linn",], aes(x = X, y = Y), colour = "black") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Narva linn",], aes(label = "Narva"), nudge_y = -18000, nudge_x = 0, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Pärnu linn",], aes(x = X, y = Y), colour = "black") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Pärnu linn",], aes(label = "Pärnu"), nudge_y = 0 , nudge_x = -12000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Kohtla-Järve linn",], aes(x = X, y = Y), colour = "black") +
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Kohtla-Järve linn",], aes(label = "Kohtla-Järve"), nudge_y = 15000, nudge_x = 0, label.padding = unit(.1, "lines"))

#UA pop pre war
ggraph(OD_coord_layout) +
  geom_sf(data= Riigikogu23$geometry, aes(fill = Riigikogu23$PercentUkrainian)) +
  scale_fill_gradient(low = "#c9cff9", high = "#0014a4", name = "Share of the population composed of ethnic Ukrainians", guide = guide_colorbar(title.position = "top")) +
  theme(legend.position = "bottom") +
  theme(legend.title.align = .5) +
  theme(legend.key.width = unit(2.5, "lines")) +
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tallinn",], aes(x = X, y = Y), colour = "white") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tallinn",], aes(label = ONIMI), nudge_y = 15000, nudge_x = -25000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Tartu linn",], aes(x = X, y = Y), colour = "black",) + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Tartu linn",], aes(label = "Tartu"), nudge_y =0 , nudge_x = 20000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Narva linn",], aes(x = X, y = Y), colour = "black") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Narva linn",], aes(label = "Narva"), nudge_y = -18000, nudge_x = 0, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Pärnu linn",], aes(x = X, y = Y), colour = "black") + 
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Pärnu linn",], aes(label = "Pärnu"), nudge_y = 0 , nudge_x = -12000, label.padding = unit(.1, "lines")) + 
  geom_point(data = EestiCent[EestiCent$ONIMI == "Kohtla-Järve linn",], aes(x = X, y = Y), colour = "black") +
  geom_sf_label(data = shp_municipalities[shp_municipalities$ONIMI == "Kohtla-Järve linn",], aes(label = "Kohtla-Järve"), nudge_y = 15000, nudge_x = 0, label.padding = unit(.1, "lines"))



## Mechanism Checks ##
#HTE: Public goods EKRE: Debt Burden

EKRE_DiDPub_D <- lm_robust(EKRE ~ Refugees*Post*Debt.Burden + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(EKRE_DiDPub_D)

EKRE_PrePub_D <- lm_robust(EKRE ~ Refugees*Post*Debt.Burden + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(EKRE_PrePub_D)

#Class size

EKRE_DiDPub_C <- lm_robust(EKRE ~  Refugees*Post*Stu.Class + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(EKRE_DiDPub_C)

EKRE_PrePub_C <- lm_robust(EKRE ~ Refugees*Post*Stu.Class +  Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(EKRE_PrePub_C)

#subsistence benefits

EKRE_DiDPub_S <- lm_robust(EKRE ~  Refugees*Post*Sub.Ben + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(EKRE_DiDPub_S)

EKRE_PrePub_S <- lm_robust(EKRE ~  Refugees*Post*Sub.Ben + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(EKRE_PrePub_S)


#HTE: Public goods Ref: Debt Burden

REF_DiDPub_D <- lm_robust(REF ~ Refugees*Post*Debt.Burden + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(REF_DiDPub_D)

REF_PrePub_D <- lm_robust(REF ~ Refugees*Post*Debt.Burden + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(REF_PrePub_D)

#Class size

REF_DiDPub_C <- lm_robust(REF ~  Refugees*Post*Stu.Class + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(REF_DiDPub_C)

REF_PrePub_C <- lm_robust(EKRE ~ Refugees*Post*Stu.Class +  Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(REF_PrePub_C)

#subsistence benefits

REF_DiDPub_S <- lm_robust(REF ~  Refugees*Post*Sub.Ben + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(REF_DiDPub_S)

REF_PrePub_S <- lm_robust(REF ~  Refugees*Post*Sub.Ben + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(REF_PrePub_S)

#HTE: Public goods KESK: Debt Burden

KESK_DiDPub_D <- lm_robust(KESK ~ Refugees*Post*Debt.Burden + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(KESK_DiDPub_D)

KESK_PrePub_D <- lm_robust(KESK ~ Refugees*Post*Debt.Burden + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(KESK_PrePub_D)

#Class size

KESK_DiDPub_C <- lm_robust(KESK ~  Refugees*Post*Stu.Class + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(KESK_DiDPub_C)

KESK_PrePub_C <- lm_robust(KESK ~ Refugees*Post*Stu.Class +  Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(KESK_PrePub_C)

#subsistence benefits

KESK_DiDPub_S <- lm_robust(KESK ~  Refugees*Post*Sub.Ben + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(KESK_DiDPub_S)

KESK_PrePub_S <- lm_robust(KESK ~  Refugees*Post*Sub.Ben + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(KESK_PrePub_S)


#Public goods Index
#Construction
RiigikoguDiD_Pub$Debt.stan <- standardize(RiigikoguDiD_Pub$Debt.Burden) #Works!
RiigikoguDiD_Pub$Class.stan <- standardize(RiigikoguDiD_Pub$Stu.Class) 
RiigikoguDiD_Pub$Ben.stan <- standardize(RiigikoguDiD_Pub$Sub.Ben) 

RiigikoguDiD_Pub$Index <- RiigikoguDiD_Pub$Debt.stan + RiigikoguDiD_Pub$Class.stan + RiigikoguDiD_Pub$Ben.stan
RiigikoguDiD_Pub$Index <- standardize(RiigikoguDiD_Pub$Index)

RiigikoguDiD_Pub$Index.bin <- ifelse(RiigikoguDiD_Pub$Index <= 0, 0, 1)

#Pre-index
RiigikoguPre_Pub$Debt.stan <- standardize(RiigikoguPre_Pub$Debt.Burden) 
RiigikoguPre_Pub$Class.stan <- standardize(RiigikoguPre_Pub$Stu.Class) 
RiigikoguPre_Pub$Ben.stan <- standardize(RiigikoguPre_Pub$Sub.Ben) 

RiigikoguPre_Pub$Index <- RiigikoguPre_Pub$Debt.stan + RiigikoguPre_Pub$Class.stan + RiigikoguPre_Pub$Ben.stan
RiigikoguPre_Pub$Index <- standardize(RiigikoguPre_Pub$Index)

RiigikoguPre_Pub$Index.bin <- ifelse(RiigikoguPre_Pub$Index <= 0, 0, 1)


#Regressions
#EKRE
EKRE_DiDPubib <- lm_robust(EKRE ~ Refugees*Post*Index.bin + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(EKRE_DiDPubib)

EKRE_PrePubib <- lm_robust(EKRE ~ Refugees*Post*Index.bin + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(EKRE_PrePubib)

#Ref
REF_DiDPubib <- lm_robust(REF ~ Refugees*Post*Index.bin + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(REF_DiDPubib)

REF_PrePubib <- lm_robust(REF ~ Refugees*Post*Index.bin + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(REF_PrePubib)

#KESK
KESK_DiDPubib <- lm_robust(KESK ~ Refugees*Post*Index.bin + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(KESK_DiDPubib)

KESK_PrePubib <- lm_robust(KESK ~ Refugees*Post*Index.bin + Refugees.Commute*Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(KESK_PrePubib)


# Labour Market Exposure
#Ukrainians by occupation (From Statistics Estonia 7/23/25; data is for 3/31/25; total number employed 12973) (UNHCR 69% Currently working) (But my data is ALL, including children. So makes more sense to use employed/total, rather than numbers given)
rm(list =ls())

load("RiigikoguDiD_Pub.Rdata")
load("RiigikoguPre_Pub.Rdata")

UALabour <- data.frame(Occupation = c("Managers", "Professionals", "Technicians", "Clerical_Support", "Services_Sales", "Agricultural", "Craft", "Machine", "Elementary", "Military", "Unknown"),
                       ShareUA = c(0.007, 0.041, 0.024, 0.034, 0.17, 0.014, 0.18, 0.13, 0.377, 0,  0.024))
UALabour$PerUA <- UALabour$ShareUA * 100
R23 <- subset(RiigikoguDiD_Pub, Year == 2023)
Munis <- R23$Admin.Name
Munis <- as.data.frame(Munis)
Munis <- rename(Munis, c("Admin.Name" = "Munis"))


OccupationMuni <- read.xlsx("Employed Persons Eesti.xlsx")
OccupationMuni <- merge(OccupationMuni, Munis, by = "Admin.Name", all.x = F, all.y = T)
OccupationMuniS <- OccupationMuni %>%
  mutate(
    across(c(3:13),
           .fns = ~./Occupation_Total)
  )

#Create estimates:
#Estimate number
Test <- data.frame(mapply(`*`, OccupationMuniS[3:13], UALabour$ShareUA))
Test$ShareSum <- rowSums(Test)
TestMunis <- cbind(Munis, Test)
TestMunis <- merge(R23[c(1,33,42)], TestMunis, by = "Admin.Name")

IndexSum <- sum(TestMunis$ShareSum)
TestMunis$Refugees.Feb27[is.na(TestMunis$Refugees.Feb27)] <- 0
Check.Ref <- sum(TestMunis$Refugees.Feb27)
EstRefEmpRateInclChildren <- 12973/Check.Ref
TestMunis$W <- EstRefEmpRateInclChildren*(TestMunis$ShareSum/((1/79)*IndexSum))
TestMunis$RefEmpEst <- TestMunis$Refugees.Feb27*TestMunis$W
RiigikoguDiD_Emp <- merge(RiigikoguDiD_Pub, TestMunis, by = "Admin.Name")

#Share of Ref employed
RiigikoguDiD_Emp$EmpPer <- RiigikoguDiD_Emp$RefEmpEst / RiigikoguDiD_Emp$Refugees.Feb27.y


#Share of Refugee unemployed 
RiigikoguDiD_Emp$UmempPer <- 1 - RiigikoguDiD_Emp$EmpPer


#Share of muni pop consist of working refugees
RiigikoguDiD_Emp$ShareEmpRef <- RiigikoguDiD_Emp$RefEmpEst / RiigikoguDiD_Emp$Pop.Total

# Share of muni pop non-working refugees
RiigikoguDiD_Emp$EstNonwork <- RiigikoguDiD_Emp$Refugees.Feb27.y - RiigikoguDiD_Emp$RefEmpEst
RiigikoguDiD_Emp$ShareUnempRef <- RiigikoguDiD_Emp$EstNonwork / RiigikoguDiD_Emp$Pop.Total

#add these variables into spatial models 
load("ODMun.Rdata")
Riigikogu23 <- subset(RiigikoguDiD_Emp, Year == 2023)

#Take out NA muni for the share ref emp/unemp models
NA.id <- subset(Riigikogu23, is.na(Riigikogu23$EmpPer) == T)

ODMun2 <- ODMun
ODMun_NoNoRef <- ODMun2 %>% filter(ONIMI_start != c("Kihnu vald"))
ODMun_NoNoRef <- ODMun_NoNoRef %>% filter(ONIMI_start != c("Muhu vald")) 
ODMun_NoNoRef <- ODMun_NoNoRef %>% filter(ONIMI_start != c("Ruhnu vald")) 
ODMun_NoNoRef <- ODMun_NoNoRef %>% filter(ONIMI_start != c("Vormsi vald"))

ODMun_NoNoRef <- ODMun_NoNoRef %>% filter(ONIMI_end != c("Kihnu vald"))
ODMun_NoNoRef <- ODMun_NoNoRef %>% filter(ONIMI_end != c("Muhu vald")) 
ODMun_NoNoRef <- ODMun_NoNoRef %>% filter(ONIMI_end != c("Ruhnu vald")) 
ODMun_NoNoRef <- ODMun_NoNoRef %>% filter(ONIMI_end != c("Vormsi vald"))

ODMun_NoNoRef$MoversShare <- ODMun_NoNoRef$RegularMovers/ODMun_NoNoRef$Population

#How deal with same muni people? Subtract them out? Or is there a normalization procedure that could solve the issue?
#Make adjacency matrix as is not by share. Then once thats down, zero the diagonals, then normalize so each has weights equal to 1

#Then edgelist -> adjacency matrix
ODMunEL_NoNoRef <- graph_from_data_frame(ODMun_NoNoRef, directed = T)
ODMunMatrix_NoNoRef <- as_adjacency_matrix(ODMunEL_NoNoRef, attr = "RegularMovers")

#To matrix again
ODMunMatrix2_NoNoRef <- as.matrix(ODMunMatrix_NoNoRef)

#Zero diagonal 
diag(ODMunMatrix2_NoNoRef) <- 0
#Normalize to 1
ODMumMatrix3_NoNoRef <- normalize.rows(ODMunMatrix2_NoNoRef, method = "manhattan")
ODMunW_NoNoRef <- ODMumMatrix3_NoNoRef

Riigikogu23_NoNoRef <- subset(Riigikogu23, Admin.Name != "Kihnu vald")
Riigikogu23_NoNoRef <- subset(Riigikogu23_NoNoRef, Admin.Name != "Muhu vald")
Riigikogu23_NoNoRef <- subset(Riigikogu23_NoNoRef, Admin.Name != "Ruhnu vald")
Riigikogu23_NoNoRef <- subset(Riigikogu23_NoNoRef, Admin.Name != "Vormsi vald")



ODMunList_NoNoRef<- mat2listw(ODMunW_NoNoRef, style = "M")

#Ref Share Employed lags 

Riigikogu23_NoNoRef$Commute.EmpPer <- lag.listw(var = Riigikogu23_NoNoRef$EmpPer, x = ODMunList_NoNoRef)
Riigikogu23_NoNoRef$Commute.UnempPer <- lag.listw(var = Riigikogu23_NoNoRef$UmempPer, x = ODMunList_NoNoRef)

RiigikoguDiD_NoNoRef <- subset(RiigikoguDiD_Emp, Admin.Name != "Kihnu vald")
RiigikoguDiD_NoNoRef <- subset(RiigikoguDiD_NoNoRef, Admin.Name != "Muhu vald")
RiigikoguDiD_NoNoRef <- subset(RiigikoguDiD_NoNoRef, Admin.Name != "Ruhnu vald")
RiigikoguDiD_NoNoRef <- subset(RiigikoguDiD_NoNoRef, Admin.Name != "Vormsi vald")

RiigikoguPre_Emp <- merge(RiigikoguPre_Pub, Riigikogu23_NoNoRef[c(1,76,81)], by = "Admin.Name", all.x = T)

RiigikoguPre_NoNoRef <- subset(RiigikoguPre_Emp, Admin.Name != "Kihnu vald")
RiigikoguPre_NoNoRef <- subset(RiigikoguPre_NoNoRef, Admin.Name != "Muhu vald")
RiigikoguPre_NoNoRef <- subset(RiigikoguPre_NoNoRef, Admin.Name != "Ruhnu vald")
RiigikoguPre_NoNoRef <- subset(RiigikoguPre_NoNoRef, Admin.Name != "Vormsi vald")

RiigikoguDiD_NoNoRef <- merge(RiigikoguDiD_NoNoRef, Riigikogu23_NoNoRef[c(1,76,81)], by = "Admin.Name", all.x = T)

RiigikoguDiD_NoNoRef <- rename(RiigikoguDiD_NoNoRef, c("Refugees" = "Refugees.x"))
RiigikoguDiD_NoNoRef <- rename(RiigikoguDiD_NoNoRef, c("EmpPer" = "EmpPer.x"))

#Model running time. 

EKRE_DIDPerEmp <- lm_robust(EKRE ~ Refugees*Post*EmpPer + Refugees.Commute*Post*Commute.EmpPer, clusters = Admin.Name, data = RiigikoguDiD_NoNoRef)
summary(EKRE_DIDPerEmp) 

EKRE_PrePerEmp <- lm_robust(EKRE ~ Refugees*Post*EmpPer + Refugees.Commute*Post*Commute.EmpPer, clusters = Admin.Name, data = RiigikoguPre_NoNoRef)
summary(EKRE_PrePerEmp) 

REF_DIDPerEmp <- lm_robust(REF ~ Refugees*Post*EmpPer + Refugees.Commute*Post*Commute.EmpPer, clusters = Admin.Name, data = RiigikoguDiD_NoNoRef)
summary(REF_DIDPerEmp)

REF_PrePerEmp <- lm_robust(REF ~ Refugees*Post*EmpPer + Refugees.Commute*Post*Commute.EmpPer, clusters = Admin.Name, data = RiigikoguPre_NoNoRef)
summary(REF_PrePerEmp) 

KESK_DIDPerEmp <- lm_robust(KESK ~ Refugees*Post*EmpPer + Refugees.Commute*Post*Commute.EmpPer, clusters = Admin.Name, data = RiigikoguDiD_NoNoRef)
summary(KESK_DIDPerEmp) 

KESK_PrePerEmp <- lm_robust(KESK ~ Refugees*Post*EmpPer + Refugees.Commute*Post*Commute.EmpPer, clusters = Admin.Name, data = RiigikoguPre_NoNoRef)
summary(KESK_PrePerEmp)

#Mechanism exploration: Distance to Russian border
#Program in the russian border

  rm(list =ls())

  load("RiigikoguDiD_Dist.Rdata")
  load("RiigikoguPre_Dist.Rdata")
  
EKRE_DIDDist <- lm_robust(EKRE ~ Refugees*Post*muni_dist + Refugees.Commute*Post*muni_dist, clusters = Admin.Name, data = RiigikoguDiD_Dist)
summary(EKRE_DIDDist) 

EKRE_PreDist <- lm_robust(EKRE ~ Refugees*Post*muni_dist + Refugees.Commute*Post*muni_dist, clusters = Admin.Name, data = RiigikoguPre_Dist)
summary(EKRE_PreDist) 

REF_DIDDist <- lm_robust(REF ~ Refugees*Post*muni_dist + Refugees.Commute*Post*muni_dist, clusters = Admin.Name, data = RiigikoguDiD_Dist)
summary(REF_DIDDist) 

REF_PreDist <- lm_robust(REF ~ Refugees*Post*muni_dist + Refugees.Commute*Post*muni_dist, clusters = Admin.Name, data = RiigikoguPre_Dist)
summary(REF_PreDist) 

KESK_DIDDist <- lm_robust(KESK ~ Refugees*Post*muni_dist + Refugees.Commute*Post*muni_dist, clusters = Admin.Name, data = RiigikoguDiD_Dist)
summary(KESK_DIDDist) 

KESK_PreDist <- lm_robust(KESK ~ Refugees*Post*muni_dist + Refugees.Commute*Post*muni_dist, clusters = Admin.Name, data = RiigikoguPre_Dist)
summary(KESK_PreDist)   

#Table 1 summary statistics
summary(RiigikoguPre_Pub$REF[RiigikoguPre_Pub$Year == 2015])
sd(RiigikoguPre_Pub$REF[RiigikoguPre_Pub$Year == 2015])

summary(RiigikoguPre_Pub$EKRE[RiigikoguPre_Pub$Year == 2015])
sd(RiigikoguPre_Pub$EKRE[RiigikoguPre_Pub$Year == 2015])

summary(RiigikoguPre_Pub$KESK[RiigikoguPre_Pub$Year == 2015])
sd(RiigikoguPre_Pub$KESK[RiigikoguPre_Pub$Year == 2015])

summary(RiigikoguDiD_Pub$REF[RiigikoguDiD_Pub$Year == 2019])
sd(RiigikoguDiD_Pub$REF[RiigikoguDiD_Pub$Year == 2019])

summary(RiigikoguDiD_Pub$EKRE[RiigikoguDiD_Pub$Year == 2019])
sd(RiigikoguDiD_Pub$EKRE[RiigikoguDiD_Pub$Year == 2019])

summary(RiigikoguDiD_Pub$KESK[RiigikoguDiD_Pub$Year == 2019])
sd(RiigikoguDiD_Pub$KESK[RiigikoguDiD_Pub$Year == 2019])

summary(RiigikoguDiD_Pub$REF[RiigikoguDiD_Pub$Year == 2023])
sd(RiigikoguDiD_Pub$REF[RiigikoguDiD_Pub$Year == 2023])

summary(RiigikoguDiD_Pub$EKRE[RiigikoguDiD_Pub$Year == 2023])
sd(RiigikoguDiD_Pub$EKRE[RiigikoguDiD_Pub$Year == 2023])

summary(RiigikoguDiD_Pub$KESK[RiigikoguDiD_Pub$Year == 2023])
sd(RiigikoguDiD_Pub$KESK[RiigikoguDiD_Pub$Year == 2023])

summary(RiigikoguDiD_Pub$Refugees[RiigikoguDiD_Pub$Year == 2023])
sd(RiigikoguDiD_Pub$Refugees[RiigikoguDiD_Pub$Year == 2023])

summary(RiigikoguDiD_Pub$Refugees.Commute[RiigikoguDiD_Pub$Year == 2023])
sd(RiigikoguDiD_Pub$Refugees.Commute[RiigikoguDiD_Pub$Year == 2023])


#### With Tallinn ####
#DiD 

EKRE_DiD <- lm_robust(EKRE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(EKRE_DiD)


REF_DiD <- lm_robust(REF ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(REF_DiD)

KESK_DiD <- lm_robust(KESK ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(KESK_DiD)

#Step 12: Pretrends

EKRE_Pre <- lm_robust(EKRE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(EKRE_Pre)

REF_Pre <- lm_robust(REF ~ Refugees + Post  + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(REF_Pre)

KESK_Pre <- lm_robust(KESK ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(KESK_Pre)


#Robustness checks
#Step 13: differential trends

EKRE_DiDC <- lm_robust(EKRE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(EKRE_DiDC)

EKRE_PreC <- lm_robust(EKRE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(EKRE_PreC)

REF_DiDC <- lm_robust(REF ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(REF_DiDC)

REF_PreC <- lm_robust(REF ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(REF_PreC)

KESK_DiDC <- lm_robust(KESK ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(KESK_DiDC)

KESK_PreC <- lm_robust(KESK ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(KESK_PreC)

IE_DiDC <- lm_robust(IE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + PercentRussian + PercentRussian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(IE_DiDC)

IE_PreC <- lm_robust(IE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + PercentRussian + PercentRussian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(IE_PreC)

SDE_DiDC <- lm_robust(SDE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + PercentRussian + PercentRussian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguDiD_Pub)
summary(SDE_DiDC)

SDE_PreC <- lm_robust(SDE ~ Refugees + Post + Refugees:Post + Refugees.Commute + Refugees.Commute:Post + PercentUkrainian + PercentUkrainian:Post + PercentRussian + PercentRussian:Post + log(Pop.Total) + log(Pop.Total):Post, clusters = Admin.Name, data = RiigikoguPre_Pub)
summary(SDE_PreC)

#New figure: Pre-post with line, Divided into two figures; one for nativist one for not

tidy_EKRE_DiD_Error <- EKRE_DiDC %>% tidy(conf.int = T)
tidy_EKRE_DiD_Error$Post <- 1
tidy_EKRE_Pre_Error <- EKRE_PreC %>% tidy(conf.int = T)
tidy_EKRE_Pre_Error$Post <- 0

tidy_EKRE <- rbind(tidy_EKRE_DiD_Error, tidy_EKRE_Pre_Error)

tidy_IE_DiD_Error <- IE_DiDC %>% tidy(conf.int = T)
tidy_IE_DiD_Error$Post <- 1
tidy_IE_Pre_Error <- IE_PreC %>% tidy(conf.int = T)
tidy_IE_Pre_Error$Post <- 0

tidy_IE <- rbind(tidy_IE_DiD_Error, tidy_IE_Pre_Error)

tidy_REF_DiD_Error <- REF_DiDC %>% tidy(conf.int = T)
tidy_REF_DiD_Error$Post <- 1
tidy_REF_Pre_Error <- REF_PreC %>% tidy(conf.int = T)
tidy_REF_Pre_Error$Post <- 0

tidy_REF <- rbind(tidy_REF_DiD_Error, tidy_REF_Pre_Error)


tidy_KESK_DiD_Error <- KESK_DiDC %>% tidy(conf.int = T)
tidy_KESK_DiD_Error$Post <- 1
tidy_KESK_Pre_Error <- KESK_PreC %>% tidy(conf.int = T)
tidy_KESK_Pre_Error$Post <- 0

tidy_KESK <- rbind(tidy_KESK_DiD_Error, tidy_KESK_Pre_Error)


tidy_SDE_DiD_Error <- SDE_DiDC %>% tidy(conf.int = T)
tidy_SDE_DiD_Error$Post <- 1
tidy_SDE_Pre_Error <- SDE_PreC %>% tidy(conf.int = T)
tidy_SDE_Pre_Error$Post <- 0

tidy_SDE <- rbind(tidy_SDE_DiD_Error, tidy_SDE_Pre_Error)

tidy_native <- rbind(tidy_EKRE, tidy_IE)

DIDNative <- tidy_native %>%
  filter(term == "Refugees:Post" | term=="Post:Refugees.Commute" ) %>%
  mutate(term = factor(term, levels = c("Refugees:Post", "Post:Refugees.Commute"))) %>%
  mutate(outcome = factor(outcome, levels = c("EKRE", "IE"))) %>%
  mutate(Post = factor(Post, levels = c(0,1))) %>% 
  ggplot(aes(x = Post, y = estimate, group = interaction(term, outcome))) +
  geom_hline(yintercept = 0, linetype =1) +
  scale_x_discrete(labels = c("Pre-trends Estimate", "DiD Estimate")) +
  geom_line(aes(color = outcome), linetype = "dashed",  position = position_dodge(width = 0.5)) +
  geom_point(aes(fill = outcome, shape = term), colour = "black", size = 4, position = position_dodge(width = 0.5))+
  scale_fill_manual(values = c("darkblue", "magenta")) +
  scale_shape_manual(values = c(21, 22), labels =c("Refugees*Post", "Refugees.Commute*Post")) +
  geom_linerange(aes(ymin = conf.low, ymax = conf.high, color = outcome),  position = position_dodge(width = 0.5)) +
  scale_color_manual(values = c("darkblue", "magenta"), labels = c("EKRE", "Isamaa")) +
  guides(fill = "none") +
  labs(x = "Pre-trend Placebo Test versus DiD Test", 
       title = "DiD Estimates for Nativist Parties with Controls",
       color = "Party",
       shape = "Variable")
DIDNative


tidy_other <- rbind(tidy_REF, tidy_KESK, tidy_SDE)

DIDOther <- tidy_other %>%
  filter(term == "Refugees:Post" | term=="Post:Refugees.Commute" ) %>%
  mutate(term = factor(term, levels = c("Refugees:Post", "Post:Refugees.Commute"))) %>%
  mutate(outcome = factor(outcome, levels = c("REF", "KESK", "SDE"))) %>%
  mutate(Post = factor(Post, levels = c(0,1))) %>% 
  ggplot(aes(x = Post, y = estimate, group = interaction(term, outcome))) +
  geom_hline(yintercept = 0, linetype =1) +
  scale_x_discrete(labels = c("Pre-trends Estimate", "DiD Estimate")) +
  geom_line(aes(color = outcome), linetype = "dashed",  position = position_dodge(width = 0.5)) +
  geom_point(aes(fill = outcome, shape = term), colour = "black", size = 4, position = position_dodge(width = 0.6))+
  scale_fill_manual(values = c("gold", "green", "red")) +
  scale_shape_manual(values = c(21, 22), labels = c("Refugees*Post", "Refugees.Commute*Post")) +
  geom_linerange(aes(ymin = conf.low, ymax = conf.high, color = outcome),  position = position_dodge(width = 0.6)) +
  scale_color_manual(values = c("gold", "green", "red"), labels = c("Reform", "Centre", "SDE")) +
  guides(fill = "none") +
  labs(x = "Pre-trend Placebo Test versus DiD Test", 
       title = "DiD Estimates for Non-Nativist Parties with Controls",
       color = "Party",
       shape = "Variable")
DIDOther

#Step 15: Binarization robustness check
load("ODMunW.Rdata")
ODMunList<- mat2listw(ODMunW, style = "M")
#Make binarization variables
RiigikoguDiD_Pub$RefBin <- ifelse(RiigikoguDiD_Pub$Refugees >= .01, 1, 0)
RiigikoguPre_Pub$RefBin <- ifelse(RiigikoguPre_Pub$Refugees >= .01, 1, 0)
Riigikogu23 <- subset(RiigikoguDiD_Pub, RiigikoguDiD_Pub$Year == 2023)
Riigikogu23$CommuteBin <- lag.listw(var = Riigikogu23$RefBin, x = ODMunList)
RiigikoguDiD3 <- merge(RiigikoguDiD_Pub, Riigikogu23[c(1,61)], all.x = T, all.y = F, by = c("Admin.Name"))
RiigikoguPreBin <- merge(RiigikoguPre_Pub, Riigikogu23[c(1,60,61)], all.x = T, all.y =F, by = c("Admin.Name"))
RiigikoguPreBin <- rename(RiigikoguPreBin, RefBin = RefBin.x)


EKRE_Bin <- lm_robust(EKRE ~ RefBin + Post + RefBin:Post + CommuteBin + CommuteBin:Post, clusters = Admin.Name, data = RiigikoguDiD3)
summary(EKRE_Bin)

REF_Bin <- lm_robust(REF ~ RefBin + Post + RefBin:Post + CommuteBin + CommuteBin:Post, clusters = Admin.Name, data = RiigikoguDiD3)
summary(REF_Bin)

KESK_Bin <- lm_robust(KESK ~ RefBin + Post + RefBin:Post + CommuteBin + CommuteBin:Post, clusters = Admin.Name, data = RiigikoguDiD3)
summary(KESK_Bin)


#Step 12: Pretrends

EKRE_BinPre <- lm_robust(EKRE ~ RefBin + Post + RefBin:Post + CommuteBin + CommuteBin:Post, clusters = Admin.Name, data = RiigikoguPreBin)
summary(EKRE_BinPre)

REF_BinPre <- lm_robust(REF ~ RefBin + Post + RefBin:Post + CommuteBin + CommuteBin:Post, clusters = Admin.Name, data = RiigikoguPreBin)
summary(REF_BinPre)

KESK_BinPre <- lm_robust(KESK ~ RefBin + Post + RefBin:Post + CommuteBin + CommuteBin:Post, clusters = Admin.Name, data = RiigikoguPreBin)
summary(KESK_BinPre)


