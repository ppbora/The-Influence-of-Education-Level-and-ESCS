library(lavaan)

datPI <- read.table('C:/Users/earne/iCloudDrive/Chlula/Intro SEM/PISA2022_THA_Datafile.csv',sep=',', header=TRUE)

dat.pisa <- data.frame(
  ESCS = datPI$ESCS)
#Agree/disagree: I keep my emotions under control.
#Agree/disagree: I get mad easily.
#Agree/disagree: I change my mood a lot.
#Agree/disagree: I overreact to every little thing in life.
#Agree/disagree: I stay calm even in tense situations.
#Agree/disagree: I am easily upset.
#Agree/disagree: I know how to control my feelings.
#Agree/disagree: I have unpredictable emotions.
#Agree/disagree: I am moody.
#Agree/disagree: I get frustrated quickly.



#Agree/disagree: I get nervous easily.
#Agree/disagree: I am more relaxed than most people I know.
#Agree/disagree: I worry about many things.
#Agree/disagree: I panic easily.
#Agree/disagree: I am able to work under pressure.
#Agree/disagree: I remain calm under stress.
#Agree/disagree: I feel nervous about approaching exams.
#Agree/disagree: I can recover quickly after something bad has happened.
#Agree/disagree: I handle stress well.
#Agree/disagree: I am afraid of many things.


#Agree/disagree: I am careful with what I say to others.
#Agree/disagree: I get easily distracted.
#Agree/disagree: I say the first thing that comes to my mind.
#Agree/disagree: I like to make sure there are no mistakes.
#Agree/disagree: I carefully check homework before turning it in.
#Agree/disagree: I stop to think before acting.
#Agree/disagree: I rush into activities without thinking.
#Agree/disagree: I wait for my turn to speak in class.
#Agree/disagree: I am more impulsive than most people I know.
#Agree/disagree: I think carefully before doing something.

dat.pisa$a1 <- datPI$ST313Q01JA
dat.pisa$a2 <- datPI$ST313Q02JA
dat.pisa$a3 <- datPI$ST313Q03JA
dat.pisa$a4 <- datPI$ST313Q04JA
dat.pisa$a5 <- datPI$ST313Q05JA
dat.pisa$a6 <- datPI$ST313Q06JA
dat.pisa$a7 <- datPI$ST313Q07JA
dat.pisa$a8 <- datPI$ST313Q08JA
dat.pisa$a9 <- datPI$ST313Q09JA
dat.pisa$a10 <- datPI$ST313Q10JA

dat.pisa$b1 <- datPI$ST345Q01JA
dat.pisa$b2 <- datPI$ST345Q02JA
dat.pisa$b3 <- datPI$ST345Q03JA
dat.pisa$b4 <- datPI$ST345Q04JA
dat.pisa$b5 <- datPI$ST345Q05JA
dat.pisa$b6 <- datPI$ST345Q06JA
dat.pisa$b7 <- datPI$ST345Q07JA
dat.pisa$b8 <- datPI$ST345Q08JA
dat.pisa$b9 <- datPI$ST345Q09JA
dat.pisa$b10 <- datPI$ST345Q10JA

dat.pisa$c1 <- datPI$ST309Q01JA
dat.pisa$c2 <- datPI$ST309Q02JA
dat.pisa$c3 <- datPI$ST309Q03JA
dat.pisa$c4 <- datPI$ST309Q04JA
dat.pisa$c5 <- datPI$ST309Q05JA
dat.pisa$c6 <- datPI$ST309Q06JA
dat.pisa$c7 <- datPI$ST309Q07JA
dat.pisa$c8 <- datPI$ST309Q08JA
dat.pisa$c9 <- datPI$ST309Q09JA
dat.pisa$c10 <- datPI$ST309Q10JA

dat.pisa$grade <- datPI$ST001D01T
dat.pisa$ESCS <- datPI$ESCS
names(datPI)
dat.pisa <- data.frame(lapply(dat.pisa, function(x) {
  x[x %in% c(95, 97, 98, 99)] <- NA
  return(x)
}))

psych::describe(dat.pisa)

dat.pisa$mid <- ifelse(dat.pisa$grade %in% c(7,8,9), 1, 0)
dat.pisa$high <- ifelse(dat.pisa$grade %in% c(10,11), 1, 0)

cfamodel <- '
emo =~ a1+a2+a3+a4+a5+a6+a7+a8+a9+a10
stress =~ b1+b2+b3+b4+b5+b6+b7+b8+b9+b10
selfcon =~ c1+c2+c3+c4+c5+c6+c7+c8+c9+c10'


model <- '
emo =~ a1+a2+a3+a4+a5+a6+a7+a8+a9+a10
stress =~ b1+b2+b3+b4+b5+b6+b7+b8+b9+b10
selfcon =~ c1+c2+c3+c4+c5+c6+c7+c8+c9+c10

emo ~ mid
stress ~ mid
selfcon ~ mid + emo +stress+ESCS
emo~~stress'

orifit <- cfa(model=cfamodel, data=dat.pisa, missing='fiml')
summary(orifit, fit=TRUE, std=TRUE)
modindices(orifit,sort = TRUE)
standardizedsolution(orifit)


cfa2model <- '
emo =~ a1+a2+a3+a4+a5+a6+a7+a8+a9+a10+c2+c3+c9
stress =~ b1+b2+b3+b4+b5+b6+b7+b8+b9+b10+c9
selfcon =~ c1+c2+c3+c4+c5+c6+c7+c8+c9+c10

a1~~a5
a5~~a7
a1~~a7

b5 ~~ b6
b6 ~~ b9
b8 ~~ b9
'

cfa2fit <- cfa(model=cfa2model, data=dat.pisa, missing='fiml')
summary(cfa2fit, fit=TRUE, std=TRUE)
modindices(cfa2fit,sort = TRUE)
standardizedsolution(cfa2fit)

vuongtest(orifit, cfa2fit,nested=TRUE)
lavTestLRT(orifit, cfa2fit)
lavResiduals(cfa2fit, type = "cov.bollen")

