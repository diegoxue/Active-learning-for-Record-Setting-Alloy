install.packages("e1071")
library(e1071) 
install.packages("randomForest")
library(randomForest)
fn.EI =  function(data.training, data.virtual){
  ego = (data.virtual[,"mean"] - max(data.training[,"YS_MPa"]))/data.virtual[,"sd"]
  z = ego
  ei.ego = data.virtual[,"sd"]*z*pnorm(z) + data.virtual[,"sd"]*dnorm(z) 
  kg = -1*abs((data.virtual[,"mean"] - max(max(data.virtual[,"mean"],max(data.training[,"YS_MPa"]))))/data.virtual[,"sd"])
  z = kg
  ei.kg = data.virtual[,"sd"]*z*pnorm(z) + data.virtual[,"sd"]*dnorm(z)  
  
  max.P = pnorm(ego, mean = data.virtual[,"mean"], sd = data.virtual[,"sd"])
  
  ei = cbind(data.virtual, ei.ego, ei.kg, max.P)
  ei = data.frame(ei)
  return (ei)
}
# Virtual data
data.virtual<- read.csv("data.training_Nature_ms_2024_05_08985_05.csv")
# Training data
data.training <-read.csv("data.training_Nature_ms_2024_05_08985_05.csv")
set.seed(11234)
rf<-randomForest(YS_MPa ~ Al+Co+Cr+Fe+Ni+Ta+CR+Recrystalize_Temp_K+Annealing_Temp_K+Homo_Temp_K+Homo_time_h+Aging_Time_K+Aging_Time_h+eeta+d_r+wf_sixsq+delta_r+vec+sigma,
                 data=data.training)
plot(data.training$YS_MPa, predict(rf,data.training))
rmserf<-sqrt(sum((data.training$YS_MPa-predict(rf,data.training))^2)/length(data.training$YS_MPa))
#abline(0,1)

#Prediction
predict.data<-predict(rf,data.virtual)


R=0
i=1
repeat{
  #    boot.sample = c(sample(n, 5, replace = FALSE), sample(n, n-5, replace = TRUE))
  set.seed(i)
  boot.sample = sample(140, 140, replace = TRUE)
  t.data.training = data.training[boot.sample,]
  rf<-randomForest(YS_MPa ~ Al+Co+Cr+Fe+Ni+Ta+CR+Recrystalize_Temp_K+Annealing_Temp_K+Homo_Temp_K+Homo_time_h+Aging_Time_K+Aging_Time_h+eeta+d_r+wf_sixsq+delta_r+vec+sigma,
                   data=t.data.training )
  predict.data1 = predict(rf,data.virtual)
  predict.data = cbind(predict.data, predict.data1)
  i=i+1
  if(i>R) break ()}
#mean
mean <-apply(as.matrix(predict.data),1,mean)
data.virtual$mean <- mean
head(mean)
#sd
sd <-apply(as.matrix(predict.data),1,sd)
data.virtual$sd <- sd
head(sd)

output2 <- fn.EI(data.training, data.virtual)
write.csv(output2, file="data.training_Nature_ms_2024_05_08985_05_Pred1.csv")
