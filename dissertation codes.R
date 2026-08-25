##dissertation codes##

rm(list=ls())
data=read.csv("C:/Users/Supra/Downloads/Music Therapy (1).csv")
#View(data)
attach(data)
names(data)
########################
##anova one-way##
##Does age distribution remain same over audiences of different streaming platforms?##
#Anova assumption check
#check for normality of responses
boxplot(Age~as.factor(Primary.streaming.service))
??qqplot
qqnorm(Age)
??shapirowilk
shapiro.test(Age)
#check for homogenity of variance throughout the groups
??bartlett
bartlett.test(Age,as.factor(Primary.streaming.service))
#anova one-way
summary(aov(Age~as.factor(Primary.streaming.service)))
qf(0.95,5,610)

b=aggregate(Age~Primary.streaming.service,data,length);b
ni=b$Age;ni
a=aggregate(Age~Primary.streaming.service,data,mean);a
yi.bar=a$Age;yi.bar
M=matrix(0,nrow=6,ncol=6)
D=matrix(0,nrow=6,ncol=6)
MSE=118.8
for(i in 1:6)
{
for(j in 1:6)
{
M[i,j]=abs(yi.bar[i]-yi.bar[j])/sqrt(MSE*((1/ni[i])+(1/ni[j])))
D[i,j]=ifelse(M[i,j]>qt(0.975,610),0,1)
}
}
M
D
########################

##anova two-way##
##Do people spend the same amount of time(hours/day) listening to music given
they use different streaming platforms and prefer different genres of music?##
summary(aov(Hours.per.day~as.factor(Primary.streaming.service)*as.factor(MusicClass)))
Music.Class <- ifelse(Fav.genre %in% c("Classical", "Jazz", "Gospel", "Folk"),
                               "retro",
                               ifelse(Fav.genre %in% c("Country", "Rock", "Metal"),
                                      "punk",
                                      ifelse(Fav.genre %in% c("EDM", "K pop", "Pop", "R&B"),
                                             "pop",
                                             "neo-urban")))
primary.streaming.service<-ifelse(Primary.streaming.service=="Spotify",
                               "Spotify",
                               ifelse(Primary.streaming.service=="YouTube Music",
                                      "Youtube",
                                      ifelse(Primary.streaming.service%in% c("Apple Music","Pandora","Other streaming service"),
                                             "Others",
                                             "none")))
levels(as.factor(primary.streaming.service))
levels(as.factor(Primary.streaming.service))
dt=data.frame(Hours.per.day,Music.Class,primary.streaming.service);dt
names(dt)

retro.spotify=dt[dt$Music.Class=='retro'&dt$Primary.streaming.service=='Spotify',1];retro.spotify
retro.Youtube=dt[dt$Music.Class=='retro'&dt$Primary.streaming.service=='YouTube Music',1];retro.Youtube
retro.others=dt[dt$Music.Class=='retro'&dt$Primary.streaming.service%in%c('Pandora','Apple Music','Other streaming service'),1];retro.others
retro.nil=dt[dt$Music.Class=='retro'&dt$Primary.streaming.service=='I do not use a streaming service.',1];retro.nil

pop.spotify=dt[dt$Music.Class=='pop'&dt$Primary.streaming.service=='Spotify',1];pop.spotify
pop.Youtube=dt[dt$Music.Class=='pop'&dt$Primary.streaming.service=='YouTube Music',1];pop.Youtube
pop.others=dt[dt$Music.Class=='pop'&dt$Primary.streaming.service%in%c('Pandora','Apple Music','Other streaming service'),1];pop.others
pop.nil=dt[dt$Music.Class=='pop'&dt$Primary.streaming.service=='I do not use a streaming service.',1];pop.nil


punk.spotify=dt[dt$Music.Class=='punk'&dt$Primary.streaming.service=='Spotify',1];punk.spotify
punk.Youtube=dt[dt$Music.Class=='punk'&dt$Primary.streaming.service=='YouTube Music',1];punk.Youtube
punk.others=dt[dt$Music.Class=='punk'&dt$Primary.streaming.service%in%c('Pandora','Apple Music','Other streaming service'),1];punk.others
punk.nil=dt[dt$Music.Class=='punk'&dt$Primary.streaming.service=='I do not use a streaming service.',1];punk.nil


urban.spotify=dt[dt$Music.Class=='neo-urban'&dt$Primary.streaming.service=='Spotify',1];urban.spotify
urban.Youtube=dt[dt$Music.Class=='neo-urban'&dt$Primary.streaming.service=='YouTube Music',1];urban.Youtube
urban.others=dt[dt$Music.Class=='neo-urban'&dt$Primary.streaming.service%in%c('Pandora','Apple Music','Other streaming service'),1];urban.others
urban.nil=dt[dt$Music.Class=='neo-urban'&dt$Primary.streaming.service=='I do not use a streaming service.',1];urban.nil

n11=length(retro.spotify)
n21=length(retro.Youtube)
n31=length(retro.others)
n41=length(retro.nil)

n12=length(pop.spotify)
n22=length(pop.Youtube)
n32=length(pop.others)
n42=length(pop.nil)

n13=length(punk.spotify)
n23=length(punk.Youtube)
n33=length(punk.others)
n43=length(punk.nil)

n14=length(urban.spotify)
n24=length(urban.Youtube)
n34=length(urban.others)
n44=length(urban.nil)

T11=sum(retro.spotify)
T21=sum(retro.Youtube)
T31=sum(retro.others)
T41=sum(retro.nil)

T12=sum(pop.spotify)
T22=sum(pop.Youtube)
T32=sum(pop.others)
T42=sum(pop.nil)

T13=sum(punk.spotify)
T23=sum(punk.Youtube)
T33=sum(punk.others)
T43=sum(punk.nil) 

T14=sum(urban.spotify)
T24=sum(urban.Youtube)
T34=sum(urban.others)
T44=sum(urban.nil)


index=c(11,21,31,41,12,22,32,42,13,23,33,43,14,24,34,44)
n=c(n11,n21,n31,n41,n12,n22,n32,n42,n13,n23,n33,n43,n14,n24,n34,n44)
T=c(T11,T21,T31,T41,T12,T22,T32,T42,T13,T23,T33,T43,T14,T24,T34,T44)
data.frame(index,n,T)
sum(n)
sum((T^2)/n)-((sum(T)^2)/sum(n))
sum(dt$Hours.per.day)

sum(urban.nil^2)
spotify^2=10179.5
youtube^2=1303.5625
others^2=350.75
nil^2=1052.75
12886.5625-((2280.7^2)/616)
A=matrix(c(73.138,-25.512,-34.508,-25.524,128.557,-73.156,-34.541,-73.19,147.465),nrow=3,byrow=T);A
b=c(-0.4525,-41.03955,-41.392)
beta_hat=solve(A,b)
sum(beta_hat*b)
qf(0.95,9,600)
qf(0.95,3,609)
########################

##anocova one_way##
##Do people listen to music of the same BPM given they prefer different genres of
music and are of different age?##
BPM.1=BPM[-c(472,536)]
Fav.gen.1=Fav.genre[-c(472,536)]
Age.1=Age[-c(472,536)]
summary(aov(BPM.1~as.factor(Fav.gen.1)+Age.1))
install.packages('car')
library(car)
ancova=Anova(lm(BPM.1~Fav.gen.1+Age.1),type='III')
summary(ancova)
print(ancova)
########################
##2*2 contingency table##
##Does exploratory music taste have any association with a preference for listeningto foreign language music?##
exploratory.foreign=table(Exploratory,Foreign.languages)
O.R=98*280/(171*67);O.R
data.1=as.data.frame(exploratory.foreign);data.1
fit.1=glm(data.1$Freq~.+data.1$Exploratory:data.1$Foreign.languages,data=data.1,family='poisson')
summary(fit.1)
########################
##k*l contingency table##
##Do preference for a specific streaming platform and habit of listening to music
while working have any association?##
table(primary.streaming.service,while.working)
qchisq(0.95,3)
########################
##ordinal*ordinal contingency table##
Does insomnia level (low, moderate, severe) have any association with classical
music listening frequency (never, rarely, sometimes, very frequently)?##
library(dplyr)
df=as.data.frame(round(Insomnia))
df
names(df)
df <- df %>%
  mutate(Category = case_when(
    round(Insomnia) < 4 ~ "Low",
    round(Insomnia) >= 4 & round(Insomnia)<= 7 ~ "Medium",
    round(Insomnia) > 7 ~ "High"
  ))
df
names(df)
table(df$Category,Frequency..Classical.)

########################
##2*2 contingency table##
##Do people who listen to music while working, listen to Lofi music more
frequently than those who don’t?##
lofi.freq=ifelse(Frequency..Lofi.=="Very frequently"|Frequency..Lofi.=="Sometimes",1,0)
table=table(while.working,lofi.freq)
table
datamat=matrix(c(96,30,311,179),nrow=2,byrow=T);datamat
OR=179*96/(30*311);OR
dt=as.data.frame(table);dt
fit=glm(dt$Freq~.+dt$lofi.freq:dt$while.working,data=dt,family='poisson')
summary(fit)
########################
## Are people, who listen to rap music frequently, more prone to feel higher levels of
depression?##








###################
##Predicting if someone listens to music while working based on their age, OCD level,
and preference for listening to instrumental music.##
while.working=ifelse(While.working=='Yes',1,0)
logit.fit=glm(while.working~Age+round(OCD)+Instrumentalist,family='binomial'(link='logit'))
summary(logit.fit)
fitted.logit=fitted(logit.fit)
qnorm(0.975)

chisq.logit=sum(((while.working-fitted.logit)^2)/(fitted.logit*(1-fitted.logit)))

#data.frame(sort(unique(Age)),unique(fitted.logit)[order(unique(Age))]))
#plot(sort(Age),fitted.logit[order(Age)])

pstar_logit=unique(fitted.logit[fitted.logit!=min(fitted.logit)& fitted.logit!=max(fitted.logit)])
length(pstar_logit)
length(while.working)
length(fitted.logit)
TPR1=array(dim=0)
FPR1=array(dim=0)
k1=1
Yhat1=matrix(0,nrow=304,ncol=616)
for(i in 1:304)
{
Yhat1[i,]=ifelse(fitted.logit>=pstar_logit[i],1,0)
t1=table(Yhat1[i,],while.working)
TPR1[k1]=t1[2,2]/(t1[1,2]+t1[2,2])
FPR1[k1]=t1[2,1]/(t1[1,1]+t1[2,1])
k1=k1+1
}
TPR1
FPR1
plot(sort(FPR1),TPR1[order(FPR1)],type='l',col='green',xlab='FPR',ylab='TPR')
abline(a=0,b=1,col='red')
TPR1*(1-FPR1)
dt=data.frame(pstar_logit,TPR1,FPR1,TPR1*(1-FPR1))
dt

names(dt)
dt[dt$TPR1....1...FPR1.==max(dt$TPR1....1...FPR1.),]

p.star= 0.8020756 
pred=ifelse(fitted.logit>p.star,1,0)
table(while.working,pred)


probit.fit=glm(while.working~Age+round(OCD)+Instrumentalist,family='binomial'(link='probit'))
summary(probit.fit)

##ordinal regression##
anx.ord=as.ordered(round(Anxiety)) #View(summary(anx.ord))
levels(anx.ord)
is.factor(anx.ord)
ordinal.reg=data.frame(anx.ord,Age,as.factor(While.working),Hours.per.day)
sum(is.na(ordinal.reg))
library(ordinal)
model1=clm(as.factor(anx.ord)~Age+as.factor(While.working)+Hours.per.day,data=ordinal.reg,link='logit',Hess=T)
model1
summary(model1)
predict(model1,type='class',data=ordinal.reg)
??predict
unique(fitted(model1))

library(MASS)
model2=polr(as.factor(anx.ord)~Age+as.factor(While.working)+Hours.per.day,data=ordinal.reg,Hess=T)
summary(model2)
brant(model2)
fitted.polr=predict(model2,type='class',data=ordinal.reg)
table(fitted.polr,anx.ord)
barplot(table(anx.ord),xlab='ordered anxiety levels',ylab='counts observed')
??brant
# Install and load the brant package
install.packages("brant")
library(brant)
91*100/616

# Assuming 'model' is your ordinal regression model
??brant
brant_test <- brant(model2)
??polr
