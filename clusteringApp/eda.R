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

head(merge(data2[, c(1:3)], pca_data, by="row.names"))
colnames(data[, 4:34])


