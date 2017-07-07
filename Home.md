Welcome to the Boop.r wiki!
library(ggplot2) 
library(R.matlab)
library(gridExtra)
library(reshape2)
library(grid)
Data_frommat <- readMat("Q5,6data.mat",header=T) # from mat file
df_frommat <- as.data.frame(Data_frommat) # Convert .mat data into a data frame.
#USING THE SAME EXISTING INFRASTRUCTURE AS PREVIOUS PROBLEMS
pop1=df_frommat[1:1000,1]
pop2=df_frommat[1001:2000,1]
pop3=df_frommat[2001:3000,1]
pop4=df_frommat[3001:4000,1]
pop5=df_frommat[4001:5000,1]
pop6=df_frommat[5001:6000,1]
pop7=df_frommat[6001:7000,1]
pop8=df_frommat[7001:8000,1]
pop9=df_frommat[8001:9000,1]
pop10=df_frommat[9001:10000,1]
pop11=df_frommat[10001:11000,1]
pop12=df_frommat[11001:12000,1]
d1 <- as.data.frame(pop1)
d1_m <-melt(d1)
d2 <- as.data.frame(pop2)
d2_m <-melt(d2)
d3 <- as.data.frame(pop3)
d3_m <-melt(d3)
d4 <- as.data.frame(pop4)
d4_m <-melt(d4)
d5 <- as.data.frame(pop5)
d5_m <-melt(d5)
d6<- as.data.frame(pop6)
d6_m <-melt(d6)
d7 <- as.data.frame(pop7)
d7_m <-melt(d7)
d8 <- as.data.frame(pop8)
d8_m <-melt(d8)
d9 <- as.data.frame(pop9)
d9_m <-melt(d9)
d10 <- as.data.frame(pop10)
d10_m <-melt(d10)
d11 <- as.data.frame(pop11)
d11_m <-melt(d11)
d12 <- as.data.frame(pop12)
d12_m <-melt(d12)
#the below melted data frame is the value we actually use
df_fin <- rbind(d1_m,d2_m,d3_m,d4_m,d5_m,d6_m,d7_m,d8_m,d9_m,d10_m,d11_m,d12_m)
string1<- paste('Male 12 1970s \n Mean= ',round(mean(df_frommat[1:1000,1]),digits=2),"Stdev=",round(sd(df_frommat[1:1000,1]),digits=2))
string2<- paste('Male 20-29 1970s \n Mean= ',round(mean(df_frommat[1001:2000,1]),digits=2),"Stdev=",round(sd(df_frommat[1001:2000,1]),digits=2))
string3<- paste('Male 50-59 1970s \n Mean= ',round(mean(df_frommat[2001:3000,1]),digits=2),"Stdev=",round(sd(df_frommat[2001:3000,1]),digits=2))
string4<- paste('Male 12 1990s \n Mean= ',round(mean(df_frommat[3001:4000,1]),digits=2),"Stdev=",round(sd(df_frommat[3001:4000,1]),digits=2))
string5<- paste('Male 20-29 1990s \n Mean= ',round(mean(df_frommat[4001:5000,1]),digits=2),"Stdev=",round(sd(df_frommat[4001:5000,1]),digits=2))
string6<- paste('Male 50-59 1990s \n Mean= ',round(mean(df_frommat[5001:6000,1]),digits=2),"Stdev=",round(sd(df_frommat[5001:6000,1]),digits=2))
string7<- paste('Female 12 1970s \n Mean= ',round(mean(df_frommat[6001:7000,1]),digits=2),"Stdev=",round(sd(df_frommat[6001:7000,1]),digits=2))
string8<- paste('Female 20-29 1970s \n Mean= ',round(mean(df_frommat[7001:8000,1]),digits=2),"Stdev=",round(sd(df_frommat[7001:8000,1]),digits=2))
string9<- paste('Female 50-59 1970s \n Mean= ',round(mean(df_frommat[8001:9000,1]),digits=2),"Stdev=",round(sd(df_frommat[8001:9000,1]),digits=2))
string10<- paste('Female 12 1990s \n Mean= ',round(mean(df_frommat[9001:10000,1]),digits=2),"Stdev=",round(sd(df_frommat[9001:10000,1]),digits=2))
string11<- paste('Female 20-29 1990s \n Mean= ',round(mean(df_frommat[10001:11000,1]),digits=2),"Stdev=",round(sd(df_frommat[10001:11000,1]),digits=2))
string12<- paste('Female 50-59 1990s \n Mean= ',round(mean(df_frommat[11001:12000,1]),digits=2),"Stdev=",round(sd(df_frommat[11001:12000,1]),digits=2))
labx <- c(string1,string4,string7,string10,string2,string5,string8,string11,string3,string6,string9,string12) #order we have established for ease of comparison


df_fin$variable <- factor(df_fin$variable, levels = c('pop1','pop4','pop7','pop10','pop2','pop5','pop8','pop11','pop3','pop6','pop9','pop12'),ordered=TRUE)
ord <- labx
box1 <- ggplot(df_fin,aes(x=variable,y=value)) +
  geom_boxplot() +
  theme(text=element_text(size=8),
        axis.text.x=element_text(angle=50,hjust=1))+
  scale_x_discrete(labels=ord)+
  ylab('Area under curve (in mg*hr/L') + xlab('Populations generated')+ ggtitle ('Q5:Boxplot of variations and means of the AUC of populations generated')
guides(fill=FALSE) # Remove redundant legend.
#####Q6a below
#USING THE SAME EXISTING INFRASTRUCTURE AS PREVIOUS PROBLEMS
pop1=df_frommat[1:1000,2]
pop2=df_frommat[1001:2000,2]
pop3=df_frommat[2001:3000,2]
pop4=df_frommat[3001:4000,2]
pop5=df_frommat[4001:5000,2]
pop6=df_frommat[5001:6000,2]
pop7=df_frommat[6001:7000,2]
pop8=df_frommat[7001:8000,2]
pop9=df_frommat[8001:9000,2]
pop10=df_frommat[9001:10000,2]
pop11=df_frommat[10001:11000,2]
pop12=df_frommat[11001:12000,2]
d1 <- as.data.frame(pop1)
d1_m <-melt(d1)
d2 <- as.data.frame(pop2)
d2_m <-melt(d2)
d3 <- as.data.frame(pop3)
d3_m <-melt(d3)
d4 <- as.data.frame(pop4)
d4_m <-melt(d4)
d5 <- as.data.frame(pop5)
d5_m <-melt(d5)
d6<- as.data.frame(pop6)
d6_m <-melt(d6)
d7 <- as.data.frame(pop7)
d7_m <-melt(d7)
d8 <- as.data.frame(pop8)
d8_m <-melt(d8)
d9 <- as.data.frame(pop9)
d9_m <-melt(d9)
d10 <- as.data.frame(pop10)
d10_m <-melt(d10)
d11 <- as.data.frame(pop11)
d11_m <-melt(d11)
d12 <- as.data.frame(pop12)
d12_m <-melt(d12)
#the below melted data frame is the value we actually use
df_fin <- rbind(d1_m,d2_m,d3_m,d4_m,d5_m,d6_m,d7_m,d8_m,d9_m,d10_m,d11_m,d12_m)
string1<- paste('Male 12 1970s \n Mean= ',round(mean(df_frommat[1:1000,2]),digits=2),"Stdev=",round(sd(df_frommat[1:1000,2]),digits=2))
string2<- paste('Male 20-29 1970s \n Mean= ',round(mean(df_frommat[1001:2000,2]),digits=2),"Stdev=",round(sd(df_frommat[1001:2000,2]),digits=2))
string3<- paste('Male 50-59 1970s \n Mean= ',round(mean(df_frommat[2001:3000,2]),digits=2),"Stdev=",round(sd(df_frommat[2001:3000,2]),digits=2))
string4<- paste('Male 12 1990s \n Mean= ',round(mean(df_frommat[3001:4000,3]),digits=2),"Stdev=",round(sd(df_frommat[3001:4000,2]),digits=2))
string5<- paste('Male 20-29 1990s \n Mean= ',round(mean(df_frommat[4001:5000,2]),digits=2),"Stdev=",round(sd(df_frommat[4001:5000,2]),digits=2))
string6<- paste('Male 50-59 1990s \n Mean= ',round(mean(df_frommat[5001:6000,2]),digits=2),"Stdev=",round(sd(df_frommat[5001:6000,2]),digits=2))
string7<- paste('Female 12 1970s \n Mean= ',round(mean(df_frommat[6001:7000,2]),digits=2),"Stdev=",round(sd(df_frommat[6001:7000,2]),digits=2))
string8<- paste('Female 20-29 1970s \n Mean= ',round(mean(df_frommat[7001:8000,2]),digits=2),"Stdev=",round(sd(df_frommat[7001:8000,2]),digits=2))
string9<- paste('Female 50-59 1970s \n Mean= ',round(mean(df_frommat[8001:9000,2]),digits=2),"Stdev=",round(sd(df_frommat[8001:9000,2]),digits=2))
string10<- paste('Female 12 1990s \n Mean= ',round(mean(df_frommat[9001:10000,2]),digits=2),"Stdev=",round(sd(df_frommat[9001:10000,2]),digits=2))
string11<- paste('Female 20-29 1990s \n Mean= ',round(mean(df_frommat[10001:11000,2]),digits=2),"Stdev=",round(sd(df_frommat[10001:11000,2]),digits=2))
string12<- paste('Female 50-59 1990s \n Mean= ',round(mean(df_frommat[11001:12000,2]),digits=2),"Stdev=",round(sd(df_frommat[11001:12000,2]),digits=2))
labx <- c(string1,string4,string7,string10,string2,string5,string8,string11,string3,string6,string9,string12) #order we have established for ease of comparison


df_fin$variable <- factor(df_fin$variable, levels = c('pop1','pop4','pop7','pop10','pop2','pop5','pop8','pop11','pop3','pop6','pop9','pop12'),ordered=TRUE)
ord <- labx
box2 <- ggplot(df_fin,aes(x=variable,y=value)) +
  geom_boxplot() +
  theme(text=element_text(size=8),
        axis.text.x=element_text(angle=50,hjust=1))+
  scale_x_discrete(labels=ord)+
  ylab('Area under curve (in mg*hr/L') + xlab('Populations generated')+ ggtitle ('Q6a:Boxplot of variations and means of the AUC of populations generated')
guides(fill=FALSE) # Remove redundant legend.
###WE HAVE 6b now
pop1=df_frommat[1:1000,3]
pop2=df_frommat[1001:2000,3]
pop3=df_frommat[2001:3000,3]
pop4=df_frommat[3001:4000,3]
pop5=df_frommat[4001:5000,3]
pop6=df_frommat[5001:6000,3]
pop7=df_frommat[6001:7000,3]
pop8=df_frommat[7001:8000,3]
pop9=df_frommat[8001:9000,3]
pop10=df_frommat[9001:10000,3]
pop11=df_frommat[10001:11000,3]
pop12=df_frommat[11001:12000,3]
d1 <- as.data.frame(pop1)
d1_m <-melt(d1)
d2 <- as.data.frame(pop2)
d2_m <-melt(d2)
d3 <- as.data.frame(pop3)
d3_m <-melt(d3)
d4 <- as.data.frame(pop4)
d4_m <-melt(d4)
d5 <- as.data.frame(pop5)
d5_m <-melt(d5)
d6<- as.data.frame(pop6)
d6_m <-melt(d6)
d7 <- as.data.frame(pop7)
d7_m <-melt(d7)
d8 <- as.data.frame(pop8)
d8_m <-melt(d8)
d9 <- as.data.frame(pop9)
d9_m <-melt(d9)
d10 <- as.data.frame(pop10)
d10_m <-melt(d10)
d11 <- as.data.frame(pop11)
d11_m <-melt(d11)
d12 <- as.data.frame(pop12)
d12_m <-melt(d12)
#the below melted data frame is the value we actually use
df_fin <- rbind(d1_m,d2_m,d3_m,d4_m,d5_m,d6_m,d7_m,d8_m,d9_m,d10_m,d11_m,d12_m)
string1<- paste('Male 12 1970s \n Mean= ',round(mean(df_frommat[1:1000,3]),digits=2),"Stdev=",round(sd(df_frommat[1:1000,3]),digits=2))
string2<- paste('Male 20-29 1970s \n Mean= ',round(mean(df_frommat[1001:2000,3]),digits=2),"Stdev=",round(sd(df_frommat[1001:2000,3]),digits=2))
string3<- paste('Male 50-59 1970s \n Mean= ',round(mean(df_frommat[2001:3000,3]),digits=2),"Stdev=",round(sd(df_frommat[2001:3000,3]),digits=2))
string4<- paste('Male 12 1990s \n Mean= ',round(mean(df_frommat[3001:4000,3]),digits=2),"Stdev=",round(sd(df_frommat[3001:4000,3]),digits=2))
string5<- paste('Male 20-29 1990s \n Mean= ',round(mean(df_frommat[4001:5000,3]),digits=2),"Stdev=",round(sd(df_frommat[4001:5000,3]),digits=2))
string6<- paste('Male 50-59 1990s \n Mean= ',round(mean(df_frommat[5001:6000,3]),digits=2),"Stdev=",round(sd(df_frommat[5001:6000,3]),digits=2))
string7<- paste('Female 12 1970s \n Mean= ',round(mean(df_frommat[6001:7000,3]),digits=2),"Stdev=",round(sd(df_frommat[6001:7000,3]),digits=2))
string8<- paste('Female 20-29 1970s \n Mean= ',round(mean(df_frommat[7001:8000,3]),digits=2),"Stdev=",round(sd(df_frommat[7001:8000,3]),digits=2))
string9<- paste('Female 50-59 1970s \n Mean= ',round(mean(df_frommat[8001:9000,3]),digits=2),"Stdev=",round(sd(df_frommat[8001:9000,3]),digits=2))
string10<- paste('Female 12 1990s \n Mean= ',round(mean(df_frommat[9001:10000,3]),digits=2),"Stdev=",round(sd(df_frommat[9001:10000,3]),digits=2))
string11<- paste('Female 20-29 1990s \n Mean= ',round(mean(df_frommat[10001:11000,3]),digits=2),"Stdev=",round(sd(df_frommat[10001:11000,3]),digits=2))
string12<- paste('Female 50-59 1990s \n Mean= ',round(mean(df_frommat[11001:12000,3]),digits=2),"Stdev=",round(sd(df_frommat[11001:12000,3]),digits=2))
labx <- c(string1,string4,string7,string10,string2,string5,string8,string11,string3,string6,string9,string12) #order we have established for ease of comparison


df_fin$variable <- factor(df_fin$variable, levels = c('pop1','pop4','pop7','pop10','pop2','pop5','pop8','pop11','pop3','pop6','pop9','pop12'),ordered=TRUE)
ord <- labx
box3 <- ggplot(df_fin,aes(x=variable,y=value)) +
  geom_boxplot() +
  theme(text=element_text(size=8),
        axis.text.x=element_text(angle=50,hjust=1))+
  scale_x_discrete(labels=ord)+
  ylab('Area under curve (in mg*hr/L') + xlab('Populations generated')+ ggtitle ('Q6b:Boxplot of variations and means of the AUC of populations generated')
guides(fill=FALSE) # Remove redundant legend.

###WE HAVE 6c now
pop1=df_frommat[1:1000,4]
pop2=df_frommat[1001:2000,4]
pop3=df_frommat[2001:3000,4]
pop4=df_frommat[3001:4000,4]
pop5=df_frommat[4001:5000,4]
pop6=df_frommat[5001:6000,4]
pop7=df_frommat[6001:7000,4]
pop8=df_frommat[7001:8000,4]
pop9=df_frommat[8001:9000,4]
pop10=df_frommat[9001:10000,4]
pop11=df_frommat[10001:11000,4]
pop12=df_frommat[11001:12000,4]
d1 <- as.data.frame(pop1)
d1_m <-melt(d1)
d2 <- as.data.frame(pop2)
d2_m <-melt(d2)
d3 <- as.data.frame(pop3)
d3_m <-melt(d3)
d4 <- as.data.frame(pop4)
d4_m <-melt(d4)
d5 <- as.data.frame(pop5)
d5_m <-melt(d5)
d6<- as.data.frame(pop6)
d6_m <-melt(d6)
d7 <- as.data.frame(pop7)
d7_m <-melt(d7)
d8 <- as.data.frame(pop8)
d8_m <-melt(d8)
d9 <- as.data.frame(pop9)
d9_m <-melt(d9)
d10 <- as.data.frame(pop10)
d10_m <-melt(d10)
d11 <- as.data.frame(pop11)
d11_m <-melt(d11)
d12 <- as.data.frame(pop12)
d12_m <-melt(d12)
#the below melted data frame is the value we actually use
df_fin <- rbind(d1_m,d2_m,d3_m,d4_m,d5_m,d6_m,d7_m,d8_m,d9_m,d10_m,d11_m,d12_m)
string1<- paste('Male 12 1970s \n Mean= ',round(mean(df_frommat[1:1000,4]),digits=2),"Stdev=",round(sd(df_frommat[1:1000,4]),digits=2))
string2<- paste('Male 20-29 1970s \n Mean= ',round(mean(df_frommat[1001:2000,4]),digits=2),"Stdev=",round(sd(df_frommat[1001:2000,4]),digits=2))
string3<- paste('Male 50-59 1970s \n Mean= ',round(mean(df_frommat[2001:3000,4]),digits=2),"Stdev=",round(sd(df_frommat[2001:3000,4]),digits=2))
string4<- paste('Male 12 1990s \n Mean= ',round(mean(df_frommat[3001:4000,4]),digits=2),"Stdev=",round(sd(df_frommat[3001:4000,4]),digits=2))
string5<- paste('Male 20-29 1990s \n Mean= ',round(mean(df_frommat[4001:5000,4]),digits=2),"Stdev=",round(sd(df_frommat[4001:5000,4]),digits=2))
string6<- paste('Male 50-59 1990s \n Mean= ',round(mean(df_frommat[5001:6000,4]),digits=2),"Stdev=",round(sd(df_frommat[5001:6000,4]),digits=2))
string7<- paste('Female 12 1970s \n Mean= ',round(mean(df_frommat[6001:7000,4]),digits=2),"Stdev=",round(sd(df_frommat[6001:7000,4]),digits=2))
string8<- paste('Female 20-29 1970s \n Mean= ',round(mean(df_frommat[7001:8000,4]),digits=2),"Stdev=",round(sd(df_frommat[7001:8000,4]),digits=2))
string9<- paste('Female 50-59 1970s \n Mean= ',round(mean(df_frommat[8001:9000,4]),digits=2),"Stdev=",round(sd(df_frommat[8001:9000,4]),digits=2))
string10<- paste('Female 12 1990s \n Mean= ',round(mean(df_frommat[9001:10000,4]),digits=2),"Stdev=",round(sd(df_frommat[9001:10000,4]),digits=2))
string11<- paste('Female 20-29 1990s \n Mean= ',round(mean(df_frommat[10001:11000,4]),digits=2),"Stdev=",round(sd(df_frommat[10001:11000,4]),digits=2))
string12<- paste('Female 50-59 1990s \n Mean= ',round(mean(df_frommat[11001:12000,4]),digits=2),"Stdev=",round(sd(df_frommat[11001:12000,4]),digits=2))
labx <- c(string1,string4,string7,string10,string2,string5,string8,string11,string3,string6,string9,string12) #order we have established for ease of comparison


df_fin$variable <- factor(df_fin$variable, levels = c('pop1','pop4','pop7','pop10','pop2','pop5','pop8','pop11','pop3','pop6','pop9','pop12'),ordered=TRUE)
ord <- labx
box4 <- ggplot(df_fin,aes(x=variable,y=value)) +
  geom_boxplot() +
  theme(text=element_text(size=8),
        axis.text.x=element_text(angle=50,hjust=1))+
  scale_x_discrete(labels=ord)+
  ylab('Area under curve (in mg*hr/L') + xlab('Populations generated')+ ggtitle ('Q6c:Boxplot of variations and means of the AUC of populations generated')
guides(fill=FALSE) # Remove redundant legend.
#############
out	<-	grid.arrange(box1,box2,box3,box4,ncol=1,nrow=4)		
ggsave(file="HW2_plot3.pdf",plot=out,width=10,height=15)