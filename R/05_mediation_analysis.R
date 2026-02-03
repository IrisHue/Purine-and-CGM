# =============================================================================
# 05_mediation_analysis.R
# =============================================================================
library(mediation)
# =============================================================================
#' Run mediation analysis for PTB as outcome
table.mediation <- a[,c("exposure","outcome.x","outcome.y")]
names(table.mediation) <- c("x","m","y")

input_data <- data
output_mediate <- data.frame()
for(i in 1:nrow(table.mediation)){
  submatr <- data.frame(age=input_data$age, 
                        BMI=input_data$BMI,
                        week=input_data$Gweek_v1,
                        del=input_data$parity,
                        kid_sex=input_data$kid_sex,
                        
                        x=input_data[,table.mediation$x[i]],
                        m=input_data[,table.mediation$m[i]],
                        y=input_data[,table.mediation$y[i]])
  submatr <- na.omit(submatr) 
  mod.mediate <- lm(m ~ x + age + BMI + week + del, data=submatr)
  summary(mod.mediate)
  
  y <- submatr$y 
  mod.outcome <- glm(y ~ m + x + age + BMI + week + del+kid_sex,  family = "binomial",data=submatr)
  summary(mod.outcome)
  set.seed(1234)  
  stat<-  mediation::mediate(mod.mediate, mod.outcome, sims = 5000, treat = "x", mediator = "m", data=submatr, robustSE = TRUE)
  result <- summary(stat)
  
  ACME <- data.frame(result$d1.p, result$d1, t(result$d1.ci)); names(ACME) <- c("p","beta","lci","uci")
  ADE <- data.frame(result$z1.p, result$z1, t(result$z1.ci)); names(ADE) <- c("p","beta","lci","uci")
  propMedia <- data.frame(result$n1.p, result$n1, t(result$n1.ci)); names(propMedia) <- c("p","beta","lci","uci")
  tEffect <- data.frame(result$tau.p, result$tau.coef, t(result$tau.ci)); names(tEffect) <- c("p","beta","lci","uci")
  output <- rbind(ACME,ADE,propMedia, tEffect)
  output <- data.frame(x=table.mediation$x[i],m=table.mediation$m[i], y=table.mediation$y[i], 
                       effect=c("ACME","ADE","propMedia","tEffect"),output)
  
  output$sig_p <- ifelse(output$p<0.05,"*",NA)
  output$sig_p[output$p<0.01] <- "**"
  output$sig_p[output$p<0.001] <- "***"
  
  output_mediate <- rbind(output_mediate, output)
}

#' Run mediation analysis for Gestational duration as outcome
table.mediation <- a[,c("exposure","outcome.x","outcome.y")]
names(table.mediation) <- c("x","m","y")

input_data <- data
output_mediate <- data.frame()
for(i in 1:nrow(table.mediation)){
  submatr <- data.frame(age=input_data$age, 
                        BMI=input_data$BMI,
                        week=input_data$Gweek_v1,
                        del=input_data$parity,
                        kid_sex=input_data$kid_sex,
                        
                        x=input_data[,table.mediation$x[i]],
                        m=input_data[,table.mediation$m[i]],
                        y=input_data[,table.mediation$y[i]])
  submatr <- na.omit(submatr) 
  mod.mediate <- lm(m ~ x + age + BMI + week + del, data=submatr)
  summary(mod.mediate)
  
  y <- submatr$y 
  mod.outcome <- lm(y ~ m + x + age + BMI + week + del+kid_sex, data=submatr)
  summary(mod.outcome)
  set.seed(123)
  stat<- mediation::mediate(mod.mediate, mod.outcome, sims = 5000, treat = "x", mediator = "m", data=submatr, robustSE = TRUE)
  result <- summary(stat)
  
  ACME <- data.frame(result$d1.p, result$d1, t(result$d1.ci)); names(ACME) <- c("p","beta","lci","uci")
  ADE <- data.frame(result$z1.p, result$z1, t(result$z1.ci)); names(ADE) <- c("p","beta","lci","uci")
  propMedia <- data.frame(result$n1.p, result$n1, t(result$n1.ci)); names(propMedia) <- c("p","beta","lci","uci")
  tEffect <- data.frame(result$tau.p, result$tau.coef, t(result$tau.ci)); names(tEffect) <- c("p","beta","lci","uci")
  output <- rbind(ACME,ADE,propMedia, tEffect)
  output <- data.frame(x=table.mediation$x[i],m=table.mediation$m[i], y=table.mediation$y[i], 
                       effect=c("ACME","ADE","propMedia","tEffect"),output)
  
  output$sig_p <- ifelse(output$p<0.05,"*",NA)
  output$sig_p[output$p<0.01] <- "**"
  output$sig_p[output$p<0.001] <- "***"
  
  output_mediate <- rbind(output_mediate, output)
}

