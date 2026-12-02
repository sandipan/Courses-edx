setwd("C:/Users/SANDIPAN DEY/Desktop/Edx/R")

a <- sample(letters[1:4], 100, replace=T)
#a <- sample(letters[1:4], 100, replace=F)
pie(table(a))

length <- rnorm(10, 180, 10)
weight <- (length/100)^2 * 25
measurements <- data.frame(cbind(length, weight))
#measurements <- round(measurements)
measurements <- round(measurements,4) 

install.packages("maps") 
library("maps") 
map("world") 
points(0, 51.5)

length(builtins())
length(search())

Q6 <- rnorm(1000)^2
hist(Q6)

Q7 <- sample(c("nurse","doctor","biomedical scientist"), 100, replace=T, c(0.5, 0.3, 0.2))
pie(table(Q7))

setwd("C:/Users/SANDIPAN DEY/Desktop/Edx/R")
unmet <- read.table("data_unmetneed1_1.csv",header=T,sep=",")
names(unmet)
#hist(unmet$wtr)
#barplot(unmet$wtr)
pie(sort(table(unmet$wtr)))


x <- 0:2
plot(x, dbinom(x, 2, 0.5), type = "h", col = "blue",     
     lwd=4, ylim= c(0,0.6)) 
curve(dnorm(x, 1, 0.8), add=T)

x <- 0:8
plot(x, dbinom(x, 8, 0.5), type = "h", col = "blue",     
     lwd=4, ylim= c(0,0.3)) 
curve(dnorm(x, 4, 1.5), add=T)
dbinom(x, 8, 0.5)

x <- 0:30
plot(x, dbinom(x, 30, 0.5), type = "h", col = "blue",     
     lwd=4, ylim= c(0,0.3)) 
curve(dnorm(x, 15, sqrt(7.5)), add=T)
dbinom(x, 30, 0.5)

set.seed(400)
NORMAL <- rnorm(10000)
UNIFORM <- runif(10000)
SKEWED <- rep(1:140, 1:140)
opar <- par() #Save original par settings. Read ?par() if you like
par(mfrow= c(3,1)) #Ask for three columns and one row in the graph
hist(NORMAL)
hist(UNIFORM)
hist(SKEWED)
par(opar) #Reset the graph parameters
#Reset can also be achieved by closing the Graphics window

par(mfrow= c(3,1)) #Ask for three columns and one row in the graph
sampl <- vector() #Create an empty vector
for(i in 1:1000) #Start a loop with 1000 rounds
  sampl <- c(sampl, mean(sample(NORMAL, 3, replace=T)))
#fill sampl with sampl, and the mean of three random items from NORMAL
mean(sampl) 
sd(sampl)
hist(sampl, xlim = c(-2, 2), main = " n = 3 " )
sampl <- vector()
for(i in 1:1000)
  sampl <- c(sampl, mean(sample(NORMAL, 6, replace=T)))
mean(sampl)
sd(sampl)
hist(sampl, xlim = c(-2, 2), main = " n = 6 " )
sampl <- vector()
for(i in 1:1000)
  sampl <- c(sampl, mean(sample(NORMAL, 300, replace=T)))
mean(sampl)
sd(sampl)
hist(sampl, xlim = c(-2, 2), main = " n = 300 " )

x <- rnorm(100000) 
y <- rnorm(100000) 
z <- rep(NA, 100000) #z is created empty but with a given size. 
system.time({ 
  for (i in 1:100000) { 
    z[i] <- x[i] + y[i] 
  } 
}) 
system.time( k <- x + y ) 

x <- seq(-4,4,0.05); plot (dnorm(x)) 
curve(dnorm(x), from= -4, to=4) 
x <- seq(-4,4,0.05); plot (dnorm(x), type="l")
#plot(density(rnorm(10000,mean=90, sd=10)))

curve(dnorm(x, mean=90, sd=10), from= 90-4*10, to=90+4*10) 
x <- seq(90-4*10,90+4*10,0.05); plot (dnorm(x, mean=90, sd=10), type="l")
pnorm(80, 90, 10)
pnorm(mean=90, sd=10, 80)
round(1-pnorm( mean=90, sd=10, 100), 2)
round(50000*(1-pnorm( mean=182, sd=7, 190)))
round(50000*(pnorm(190, 182, 7) - pnorm(180, 182, 7)))
round(qnorm(c(0.025, 0.975), 90, 10))

curve(dnorm(x, 90, 10), from= 60, to=120) 
segments(qnorm(c(0.025, 0.975), 90, 10), 0, qnorm(c(0.025, 0.975), 90, 10),
         dnorm(qnorm(c(0.025, 0.975), 90, 10), 90, 10)) 

curve(dnorm(x, 90, 10), from= 60, to=120);segments(qnorm(c(0.05, 0.95), 90, 10), 0, qnorm(c(0.05, 0.95), 90, 10), dnorm(qnorm(c(0.05, 0.95), 90, 10), 90, 10)) 

# z table
df <- NULL
for (x in seq(0, 0.6, 0.1)) {
  df <- rbind(df, data.frame(z=x, prob=round(pnorm(x),4)))
}
df

#simple z table
x<-seq(0,3,0.1)
z<-round(pnorm(x,0,1),4)
ztable <- cbind(z=x,prob=z)
head(ztable)

x <-seq(-4,4,0.1); y <-dnorm(x); plot(x,y,type="l"); 
x.points <-seq(-4,1,0.1); y.points <-dnorm(x.points) 
polygon(c(x.points,1),c(y.points,0),col="blue")

#plot(pnorm(seq(-4,4,0.5)), type='l')

#body <- read.table("http://www.amstat.org/publications/jse/datasets/body.dat.txt")
body <- read.table("body.dat.txt")
dim(body)  #Check that dimensions are 507  25
BodyMeasurements <- c("Biacromial_diameter","Biiliac_diameter", 
                      "Bitrochanteric_diameter", "Chest_depth","Chest_diameter", 
                      "Elbow_diameter","Wrist_diameter", "Knee_diameter","Ankle_diameter", 
                      "Shoulder_girth","Chest_girth", "Waist_girth","Navel_girth", 
                      "Hip_girth","Thigh_girth", "Bicep_girth","Forearm_girth", 
                      "Knee_girth","Calf_max_girth", "Ankle_min_girth","Wrist_min_girth", 
                      "Age","Weight","Height","Gender") 
names(body) <- BodyMeasurements
#The appropriate variable type of gender is factor
body$Gender <- as.factor(body$Gender)
table(body$Gender)
summary(body$Gender)
dim(body[body$Gender==0,])
dim(body[body$Gender==1,])
#dim(body[body$Gender==1]) 
#dim(body[,body$Gender==1])
dim(body[body$Gender==1,])



### Z tests
library(BSDA)
qnorm(0.95)
dnorm(1.644854)
n <- 20
x <- rnorm(n)
z.test(x,sigma.x=1)
z <- (mean(x)-0)/(1/sqrt(n))
print(n)
dnorm(z)
x1 <- rnorm(n)
x2 <- rnorm(n)
z.test(x1, sigma.x=sd(x1), x2, sigma.y=sd(x2))
z <- (mean(x1)-mean(x2))/((sd(x1) + sd(x2))/sqrt(n))
dnorm(z)
tv <- (mean(x1)-mean(x2))/((sd(x1) + sd(x2))/sqrt(n))
dt(tv, df=2*n-2)
t.test(x1, x2, var.equal=T)
t.test(x1, x2)
t.test(x1, x2, paired=T)



set.seed(897)
ME <- matrix(rnorm(24000),nrow=1000)
colnames(ME) <- c(paste("A",1:12,sep=""),paste("B",1:12,sep=""))
length(which(ME<=0))
keep <- (apply(ME[,1:12],1,mean) > 0) & (apply(ME[,13:24],1,mean) > 0)
length(keep)
sum(keep) #make sure you understand sum() applied to logicals  
head(keep)
trimmed <- apply(ME,1,function(ME){mean(ME, trim=0.05)})


nrow(ME)
#pvalues <- dnorm((apply(ME[,1:12], 1, mean) - apply(ME[,12:24], 1, mean)) / 
#          sqrt((apply(ME[,1:12], 1, var) + apply(ME[,12:24], 1, var)) / nrow(ME)))
#length(pvalues[pvalues < 0.05])
pvalues <- apply(ME,1,function(x){z.test(x[1:12], sigma.x=sd(x[1:12]), x[13:24], sigma.y=sd(x[13:24]))$p.value})
length(pvalues[pvalues <= 0.05])
pvalues <- apply(ME,1,function(x){t.test(x[1:12], x[13:24], var.equal=T)$p.value})
length(pvalues[pvalues <= 0.05])


compare.hypothesis.tests <- function(n,y,z,k)
{
  sample.size <- n
  mean1 <- y
  mean2 <- z
  standarddev <- k
  group1 <- rnorm(n, y, k)
  group2 <- rnorm(n, z, k)
  framedata <- cbind(group1, group2)
  print(framedata)
  print( list 
         (t.test(group1, group2, var.equal = T), 
          t.test(group1, group2, paired=T),  
          t.test(group1, group2, var.equal=T, alternative = "less"),
          t.test(group1, group2, var.equal=T, alternative = "greater"),
          wilcox.test(group1, group2), 
          wilcox.test(group1, group2, paired=T)))
}

set.seed(570); compare.hypothesis.tests(13,90,100,10)


groupA <-c(6.29, 6.86, 6.06, 6.64, 6.70, 7.26)
groupB <-c(6.30, 5.83, 6.50, 5.75, 6.24, 5.38)
wilcox.test(groupA, groupB) 

groupA <-c(6.29, 6.86, 6.06, 6.64, 6.70, 7.26)
Activity <- c( 1, 4, 2, 3, 6, 5)
cor(groupA, Activity)
cor(groupA, Activity, method="spearman")
cor(groupA, Activity, method="kendall")

groupA <-c(6.29, 6.86, 6.06, 6.64, 6.70, 7.26)
groupB <-c(6.30, 5.83, 6.50, 5.75, 6.24, 5.38)
groupC <-c(6.65, 6.10, 5.96, 5.37, 5.74, 5.59)
wilcox.test(groupA, groupB) 
wilcox.test(groupA, groupC) 
wilcox.test(groupB, groupC) 
kruskal.test(list(groupA, groupB, groupC))

score=c(groupA,groupB,groupC)
method=c(rep(1,length(groupA)),
         rep(2,length(groupB)),
         rep(3,length(groupC)))
method=factor(method)
anova_results=aov(score~method)        
anova_results
summary(anova_results)

pval = rep(NA, 3)
pval[1] = wilcox.test(groupA, groupB)$p.value
pval[2] = wilcox.test(groupA, groupC)$p.value
pval[3] = wilcox.test(groupB, groupC)$p.value
sum(pval < .05)
sum(pval < .05)/3

groupA <-c(6.29, 6.86, 6.06, 6.64, 6.70, 7.26)
groupB <-c(6.30, 5.83, 6.50, 5.75, 6.24, 5.38)
t.test(groupA, groupB, var.equal=T) 
#power.t.test(n=6, delta=mean(groupA)-mean(groupB))

measurements <- rnorm(40)^2
#normal <- rnorm(40, mean(measurements), sd(measurements));qqplot(measurements, normal)
qqnorm(measurements); qqline(measurements)

set.seed(12)
team <- c(rep("A",10),rep("B",10))
timeA <- rnorm(10, mean=34, sd= 10)
timeB <- rnorm(10, mean=40, sd= 10)
time <- c(timeA, timeB)
place <- rank(time)
results <- data.frame(place, time, team)
plot(time, place, pch=team)
wilcox.test(timeA, timeB) 
wilcox.test(timeA, timeB, alternative="greater") 
wilcox.test(timeA, timeB, alternative="less") 

#source("http://bioconductor.org/biocLite.R")
#biocLite("GEOquery")
library(Biobase)
library(GEOquery)
#Download GDS file, put it in the current directory, and load it:
gds <- getGEO('GDS1542') #, destdir=".")
#Or, open an existing GDS file (even if its compressed):
#gds <- getGEO(filename='GDS1542.soft.gz')
class(gds)
show(gds)
eset <- GDS2eSet(gds)
show(eset)
expdata <- exprs(eset)
dim(expdata)
head(expdata)
sum(is.na(expdata))
w <- sum(apply(is.na(expdata), 1, sum) > 0 )
w <- which(is.na(expdata))
w <- which(apply(is.na(expdata), 2, sum) > 0 )
w <- which(apply(is.na(expdata), 1, sum) > 0 )
temp <- expdata[ -w, ]
expdata <- temp
boxplot(as.data.frame(expdata))
logdata <- log2(expdata)
boxplot(as.data.frame(logdata))

probemeans <- apply(logdata, 1, mean)
probesd <- apply(logdata, 1, sd)
plot(probemeans, probesd)

q25 <- quantile(probemeans, 0.25)
whichtosave <- which(probemeans > q25)
q25logdata <- logdata[whichtosave,]
mydata <- q25logdata[apply(q25logdata, 1, IQR) > 1.5, ]
dim(mydata)[1]
tdata <- t(mydata)
tdata <- aperm(mydata, c(2,1))
tdata <- aperm(mydata)
pca <- prcomp(tdata, scale=T)
summary(pca)
plot(pca$x, type="n")
text(pca$x, rownames(pca$x), cex=0.5)
conditions <- phenoData(eset)$agent
plot(pca$x, type="n")
text(pca$x, labels=conditions, cex=0.5)
pearsonCorr <- as.dist(1 - cor(mydata))
hC <- hclust(pearsonCorr)
plot(hC, labels = sampleNames(eset))
plot(hC, labels = conditions)
library(gplots)
heatmap(mydata, col=greenred(100))
heatmap.2(mydata, col=greenred(100))

condfactor <- factor(eset$agent)
design <- model.matrix(~0+condfactor)
colnames(design) <- c("ctrl", "tnf")
design

source("http://bioconductor.org/biocLite.R")
biocLite("limma")

library(limma)
fit <- lmFit(eset, design)
contrastmatrix <- makeContrasts(tnf - ctrl,levels=design)
fit <- contrasts.fit(fit, contrastmatrix)
ebayes <- eBayes(fit)
ebayes
hist(ebayes$p.value)
results <- decideTests(ebayes)
#length(results != 0)
#sum(results == TRUE)
length(which(results != 0))
sum(results == 1 | results == -1)

vennDiagram(results)
resData <- exprs(eset)[results != 0,]
geneSymbol <- as.array(fData(eset)[,"Gene symbol"])
gs <- geneSymbol[c(which(results != 0))]
rownames(resData) <- gs
pvalues <- ebayes$p.value[results != 0,]
resData <- cbind(resData, pvalues)
adj.pvalues <- p.adjust(ebayes$p.value, method="BH")
adj.pvalues <- adj.pvalues[results != 0]
resData <- cbind(resData, adj.pvalues)
write.table(resData, "most_regulated.txt", sep="\t", quote=FALSE)

source("http://bioconductor.org/biocLite.R")
biocLite("DESeq2")
library("DESeq2")
vignette("DESeq2")
counts <- read.delim("count_table.txt")
exp.info <- data.frame(patient=rep(c("02","03","06"),2), condition=c(rep("C",3),rep("N",3)))
rownames(exp.info) <- colnames(counts)
dds <- DESeqDataSetFromMatrix(countData=counts, colData=exp.info,design=~patient+condition)
library(pheatmap)
r <- rlogTransformation(dds)
pheatmap(cor(assay(r)),annotation=exp.info)
print(plotPCA(r,intgroup="condition"))
print(plotPCA(r,intgroup="patient"))

dds <-DESeq(dds)
res <- results(dds)
res.sig <- res[which(res$padj<0.01),]
res.sig <- res.sig[order(res.sig$padj),]
write.table(res.sig,file="significant_diff_expr.txt", sep="\t",quote=F,row.names=F)
dds.alt <- DESeqDataSetFromMatrix(countData=counts, colData=exp.info,design=~condition)
dds.alt <-DESeq(dds.alt)
res.alt <- results(dds.alt)
res.alt.sig <- res.alt[which(res.alt$padj<0.01),]

biocLite("biomaRt")
library(biomaRt)
mart <- useDataset("hsapiens_gene_ensembl", useMart("ensembl"))
ensembl_genes <- rownames(res.sig)
output <- getBM(filters="ensembl_gene_id", 
                attributes=c("ensembl_gene_id", "external_gene_id"), 
                values=ensembl_genes,mart=mart)
res.sig$GeneSymbol <- output$external_gene_id

plot(res$log2FoldChange,-log(res$padj),pch=15) # pch=15 turns the points into squares
points(res.sig$log2FoldChange, -log(res.sig$padj),col="red",pch=15)
#install.packages("calibrate")
library("calibrate")
textxy(res.sig$log2FoldChange, -log(res.sig$padj),res.sig$GeneSymbol)
select = order(res$padj)[1:50] # choose the ones with lowest padj
pheatmap(assay(r[select,],scale="none"))

biocLite("topGO")
biocLite('Rgraphviz')
biocLite("org.Hs.eg.db")

library(topGO)
all <- res$padj
names(all) <- rownames(res)
all <- na.omit(all)
GOdata <- new("topGOdata",ontology = "CC", allGenes = all, 
              geneSel=function(p) p < 0.01, description ="ProstateDEGenes", 
              annot=annFUN.org, mapping="org.Hs.eg.db", ID="Ensembl")
resultFisher <- runTest(GOdata, algorithm = "classic", statistic = "fisher")
GenTable(GOdata, classicFisher = resultFisher, topNodes = 10)
library(Rgraphviz)
#showSigOfNodes(GOdata, score(resultFisher),firstSigNodes=5,useInfo='all')
showSigOfNodes(GOdata, resultFisher@score,firstSigNodes=5,useInfo='all')


##################################

#GraphsRun Code


#demo(graphics)
#---- ~~~~~~~~
# http://www.r-fiddle.org/#/  
  > #  Copyright (C) 1997-2009 The R Core Team
  > 
  > require(datasets)

> require(grDevices); require(graphics)

> ## Here is some code which illustrates some of the differences between
  > ## R and S graphics capabilities.  Note that colors are generally specified
  > ## by a character string name (taken from the X11 rgb.txt file) and that line
  > ## textures are given similarly.  The parameter "bg" sets the background
  > ## parameter for the plot and there is also an "fg" parameter which sets
  > ## the foreground color.
  > 
  > 
  > x <- stats::rnorm(50)

> opar <- par(bg = "white")

> plot(x, ann = FALSE, type = "n")

> abline(h = 0, col = gray(.90))

> lines(x, col = "green4", lty = "dotted")

> points(x, bg = "limegreen", pch = 21)

> title(main = "Simple Use of Color In a Plot",
        +       xlab = "Just a Whisper of a Label",
        +       col.main = "blue", col.lab = gray(.8),
        +       cex.main = 1.2, cex.lab = 1.0, font.main = 4, font.lab = 3)

> ## A little color wheel.	 This code just plots equally spaced hues in
  > ## a pie chart.	If you have a cheap SVGA monitor (like me) you will
  > ## probably find that numerically equispaced does not mean visually
  > ## equispaced.  On my display at home, these colors tend to cluster at
  > ## the RGB primaries.  On the other hand on the SGI Indy at work the
  > ## effect is near perfect.
  > 
  > par(bg = "gray")

> pie(rep(1,24), col = rainbow(24), radius = 0.9)

> title(main = "A Sample Color Wheel", cex.main = 1.4, font.main = 3)

> title(xlab = "(Use this as a test of monitor linearity)",
        +       cex.lab = 0.8, font.lab = 3)

> ## We have already confessed to having these.  This is just showing off X11
  > ## color names (and the example (from the postscript manual) is pretty "cute".
  > 
  > pie.sales <- c(0.12, 0.3, 0.26, 0.16, 0.04, 0.12)

> names(pie.sales) <- c("Blueberry", "Cherry",
                        + 		      "Apple", "Boston Cream", "Other", "Vanilla Cream")

> pie(pie.sales,
      +     col = c("purple","violetred1","green3","cornsilk","cyan","white"))

> title(main = "January Pie Sales", cex.main = 1.8, font.main = 1)

> title(xlab = "(Don't try this at home kids)", cex.lab = 0.8, font.lab = 3)

> ## Boxplots:  I couldn't resist the capability for filling the "box".
  > ## The use of color seems like a useful addition, it focuses attention
  > ## on the central bulk of the data.
  > 
  > par(bg="cornsilk")

> n <- 10

> g <- gl(n, 100, n*100)

> x <- rnorm(n*100) + sqrt(as.numeric(g))

> boxplot(split(x,g), col="lavender", notch=TRUE)

> title(main="Notched Boxplots", xlab="Group", font.main=4, font.lab=1)

> ## An example showing how to fill between curves.
  > 
  > par(bg="white")

> n <- 100

> x <- c(0,cumsum(rnorm(n)))

> y <- c(0,cumsum(rnorm(n)))

> xx <- c(0:n, n:0)

> yy <- c(x, rev(y))

> plot(xx, yy, type="n", xlab="Time", ylab="Distance")

> polygon(xx, yy, col="gray")

> title("Distance Between Brownian Motions")

> ## Colored plot margins, axis labels and titles.	 You do need to be
  > ## careful with these kinds of effects.	It's easy to go completely
  > ## over the top and you can end up with your lunch all over the keyboard.
  > ## On the other hand, my market research clients love it.
  > 
  > x <- c(0.00, 0.40, 0.86, 0.85, 0.69, 0.48, 0.54, 1.09, 1.11, 1.73, 2.05, 2.02)

> par(bg="lightgray")

> plot(x, type="n", axes=FALSE, ann=FALSE)

> usr <- par("usr")

> rect(usr[1], usr[3], usr[2], usr[4], col="cornsilk", border="black")

> lines(x, col="blue")

> points(x, pch=21, bg="lightcyan", cex=1.25)

> axis(2, col.axis="blue", las=1)

> axis(1, at=1:12, lab=month.abb, col.axis="blue")

> box()

> title(main= "The Level of Interest in R", font.main=4, col.main="red")

> title(xlab= "1996", col.lab="red")

> ## A filled histogram, showing how to change the font used for the
  > ## main title without changing the other annotation.
  > 
  > par(bg="cornsilk")

> x <- rnorm(1000)

> hist(x, xlim=range(-4, 4, x), col="lavender", main="")

> title(main="1000 Normal Random Variates", font.main=3)

> ## A scatterplot matrix
  > ## The good old Iris data (yet again)
  > 
  > pairs(iris[1:4], main="Edgar Anderson's Iris Data", font.main=4, pch=19)

> pairs(iris[1:4], main="Edgar Anderson's Iris Data", pch=21,
        +       bg = c("red", "green3", "blue")[unclass(iris$Species)])

> ## Contour plotting
  > ## This produces a topographic map of one of Auckland's many volcanic "peaks".
  > 
  > x <- 10*1:nrow(volcano)

> y <- 10*1:ncol(volcano)

> lev <- pretty(range(volcano), 10)

> par(bg = "lightcyan")

> pin <- par("pin")

> xdelta <- diff(range(x))

> ydelta <- diff(range(y))

> xscale <- pin[1]/xdelta

> yscale <- pin[2]/ydelta

> scale <- min(xscale, yscale)

> xadd <- 0.5*(pin[1]/scale - xdelta)

> yadd <- 0.5*(pin[2]/scale - ydelta)

> plot(numeric(0), numeric(0),
       +      xlim = range(x)+c(-1,1)*xadd, ylim = range(y)+c(-1,1)*yadd,
       +      type = "n", ann = FALSE)

> usr <- par("usr")

> rect(usr[1], usr[3], usr[2], usr[4], col="green3")

> contour(x, y, volcano, levels = lev, col="yellow", lty="solid", add=TRUE)

> box()

> title("A Topographic Map of Maunga Whau", font= 4)

> title(xlab = "Meters North", ylab = "Meters West", font= 3)

> mtext("10 Meter Contour Spacing", side=3, line=0.35, outer=FALSE,
        +       at = mean(par("usr")[1:2]), cex=0.7, font=3)

> ## Conditioning plots
  > 
  > par(bg="cornsilk")

> coplot(lat ~ long | depth, data = quakes, pch = 21, bg = "green3")

> par(opar)


d <- matrix(c(-5.67106900379, -90.2516419369,
       -73.0807766805, 83.168883969, 
       -67.7438066627, 21.6810074022, 
       -6.62173713528, -92.5743726642, 
       53.2621849358, -86.0438785752, 
       75.0142817348, -97.1096307439), nrow=6, ncol=2, byrow=T)
dist(d)