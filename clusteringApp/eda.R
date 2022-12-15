data <- read.csv("cause_of_deaths.csv")
summary(data)
colnames(data)
summary(data$Year)
data2 <- data[data$Year == 2019,]
head(data2)
colnames(data2)
pca <- prcomp(data2[,c(4:10)])

summary(pca)
data2[, "total"] <- rowSums(data2[,c(4:34)])
head(data2)
data2[, c(4:34)] <- data2[, c(4:34)] / data2[, 35]
head(data2)
rowSums(data2[, c(4:34)])

summary(prcomp(data2[, c(4:34)]))
pca_data <- data.frame(pca$x[, 1:2])
head(pca_data)

rownames(data2) <- 1:nrow(data2)
head(data2[, c(1:3)])

rownames(pca_data) <- 1:nrow(pca_data)
head(pca_data)

data_pca_dim2 <- merge(data2[, c(1:3)], pca_data, by="row.names")

head(data_pca_dim2)
colnames(data[, 4:34])

clustering <- kmeans(data_pca_dim2[,c("PC1", "PC2")], 3)
data_pca_dim2[, "cluster"] <- clustering$cluster

cluster_for_map <- data_pca_dim2[, c("Code", "cluster")]

head(cluster_for_map)
names(cluster_for_map)[names(cluster_for_map) == "Code"] <- "iso-a3"

write.csv(cluster_for_map, file="cluster_for_map.csv")
