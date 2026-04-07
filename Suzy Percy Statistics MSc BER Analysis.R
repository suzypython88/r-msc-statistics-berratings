# Final Model Selection (Standardised Results)

ber <- read.table("ber.txt", nrows=373158)
census <- read.table("census.txt")

# Split data into training and test sets
train1 <- ber[1:335844,]
test1 <- ber[335845:373157,]

# Standardise BERs
test.st <- (test1$BerRating-mean(test1$BerRating))/sd(test1$BerRating)
train.st <- (train1$BerRating-mean(train1$BerRating))/sd(train1$BerRating)

##################################################################################
# Model 1 - Original BER, County included
# Run model on Phaeton server

#Load results
pred1 <- read.table("predmod1.txt")
hist(pred1$x, breaks=25, main="A Histogram of Census Predicted BER Ratings (Model RF1)", col="dark grey", xlab="BER Ratings")
summary(pred1$x)


pred1.st <- (pred1-mean(pred1))/sd(pred1)
rmse1 <- sqrt((sum((test.st-pred1.st)^2))/length(test.st))
rmse1

par(mfrow=c(1,2))
 
# Plot standardised predictions against standardised original scores for test data
plot(test.st,pred1.st$x, pch=20, main = "Model 1 - Standardised Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(-2.5,6), ylim=c(-2.5,6), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="red")
text(-1.5,5.9, labels="Corr = 0.751", cex=0.8)
lines(ksmooth(test.st,pred1.st$x, "normal", bandwidth=2), col="orange", lwd=2, )


plot(test1$BerRating,pred1$x, pch=20, main = "Model 1 - Original Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(0,1000), ylim=c(0,1000), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="green")
text(125,975, labels="Corr = 0.751", cex=0.8)
lines(ksmooth(test1$BerRating,pred1$x, "normal", bandwidth=8, n.points=10), col="light blue", lwd=2, )

# Calculate Correlation Coefficient 
cor(test1$BerRating,pred1$x)
cor(test.st,pred1.st$x)


##################################################################################
## Returned to original scale

rmse1o <- sqrt((sum((test1$BerRating-pred1)^2))/length(test1$BerRating))
rmse1o



##################################################################################
##################################################################################
# Model 2 - Original BER, No County
# Run model on Phaeton server

#Load results
pred2 <- read.table("predmod2.txt")
hist(pred2$x, breaks=25, main="A Histogram of Census Predicted BER Ratings (Model RF2)", col="dark grey", xlab="BER Ratings")
summary(pred3$x)

pred2.st <- (pred2-mean(pred2))/sd(pred2)
rmse2 <- sqrt((sum((test.st-pred2.st)^2))/length(test.st))
rmse2
 
# Plot standardised predictions against standardised original scores for test data

plot(test.st, pred2.st$x, pch=20, main = "Model 2 - Standardised Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(-2.5,6), ylim=c(-2.5,6), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="red")
text(-1.5,5.9, labels="Corr = 0.741", cex=0.8)
lines(ksmooth(test.st,pred2.st$x, "normal", bandwidth=2), col="orange", lwd=2, )

plot(test1$BerRating, pred2$x, pch=20, main = "Model 2 - Original Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(0,1000), ylim=c(0,1000), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="green")
text(125,975, labels="Corr = 0.741", cex=0.8)
lines(ksmooth(test1$BerRating,pred2$x, "normal", bandwidth=8, n.points=10), col="light blue", lwd=2, )

# Calculate Correlation Coefficient 
cor(test1$BerRating,pred2$x)
cor(test.st,pred2.st$x)

##################################################################################
## Returned to original scale

rmse2o <- sqrt((sum((test1$BerRating-pred2)^2))/length(test1$BerRating))
rmse2o

##################################################################################
##################################################################################
# Model 3 - log(BER), County included
# Run model on Phaeton server

#Load results (on log scale)
pred3 <- read.table("predmod3.txt")
hist(pred3$x, breaks=25, main="A Histogram of Census Predicted BER Ratings (Model RF3)", col="dark grey", xlab="BER Ratings")
summary(pred3$x)

pred3.st <- (pred3-mean(pred3))/sd(pred3)
rmse3 <- sqrt((sum((test.st-pred3.st)^2))/length(test.st))
rmse3
 
# Plot standardised predictions against standardised original scores for test data

plot(test.st,pred3.st$x, pch=20, main = "Model 3 - Standardised Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(-2.5,6), ylim=c(-2.5,6), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="red")
text(-1.5,5.9, labels="Corr = 0.724", cex=0.8)
lines(ksmooth(test.st,pred3.st$x, "normal", bandwidth=2), col="orange", lwd=2)

plot(test1$BerRating,exp(pred3$x), pch=20, main = "Model 3 - Original Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(0,1000), ylim=c(0,1000), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="green")
text(125,975, labels="Corr = 0.724", cex=0.8)
lines(ksmooth(test1$BerRating,exp(pred3$x), "normal", bandwidth=8, n.points=10), col="light blue", lwd=2)

# Calculate Correlation Coefficient 
cor(test1$BerRating,pred3$x)
cor(test.st,pred3.st$x)

##################################################################################
## Returned to original scale

rmse3o <- sqrt((sum((test1$BerRating-pred3)^2))/length(test1$BerRating))
rmse3o



##################################################################################
##################################################################################
# Model 4 - log(BER), No County
# Run model on Phaeton server

#Load results (on log scale)
pred4 <- read.table("predmod4.txt")
hist(pred4$x, breaks=25, main="A Histogram of Census Predicted BER Ratings (Model RF4)", col="dark grey", xlab="BER Ratings")
summary(pred4$x)

pred4.st <- (pred4-mean(pred4))/sd(pred4)
rmse4 <- sqrt((sum((test.st-pred4.st)^2))/length(test.st))
rmse4
 
# Plot standardised predictions against standardised original scores for test data

plot(test.st,pred3.st$x, pch=20, main = "Model 4 - Standardised Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(-2.5,6), ylim=c(-2.5,6), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="red")
text(-1.5,5.9, labels="Corr = 0.715", cex=0.8)
lines(ksmooth(test.st,pred4.st$x, "normal", bandwidth=2), col="orange", lwd=2)

plot(test1$BerRating,exp(pred4$x), pch=20, main = "Model 4 - Original Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(0,1000), ylim=c(0,1000), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="green")
text(125,975, labels="Corr = 0.715", cex=0.8)
lines(ksmooth(test1$BerRating,exp(pred4$x), "normal", bandwidth=8, n.points=10), col="light blue", lwd=2)

# Calculate Correlation Coefficient 
cor(test1$BerRating,pred4$x)
cor(test.st,pred4.st$x)

##################################################################################
## Returned to original scale

rmse4o <- sqrt((sum((test1$BerRating-pred4)^2))/length(test1$BerRating))
rmse4o



##################################################################################
##################################################################################
# Model 5 - Quasipoisson GLM, County included

# Fit model to training data
fit5 <- glm(BerRating ~ County1 + HouseType1 + Heating1 + Period1, family=quasipoisson(link="log"), data=train1)

# Predict BERs
pred5 <- predict(fit5,test1)
pred5.st <- (pred5-mean(pred5))/sd(pred5) 

# Calculate RMSE
rmse5 <- sqrt((sum((test.st-pred5.st)^2))/length(test.st))
rmse5

# Plot predictions against true values
plot(test.st,pred5.st, pch=20, main = "Model 5 - Standardised Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(-2.5,6), ylim=c(-2.5,6), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="red")
text(-1.5,5.9, labels="Corr = 0.71", cex=0.8)
lines(ksmooth(test.st,pred5.st, "normal", bandwidth=2), col="orange", lwd=2)

plot(test1$BerRating,pred.e, pch=20, main = "Model 5 - Original Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(0,1000), ylim=c(0,1000), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="green")
text(125,975, labels="Corr = 0.71", cex=0.8)
lines(ksmooth(test1$BerRating,pred.e, "normal", bandwidth=8, n.points=10), col="light blue", lwd=2)


# Calculate Correlation Coefficient 
cor(test1$BerRating,pred5)
cor(test.st,pred5.st)

##################################################################################
## Returned to original scale
pred.e <- exp(pred5)

rmse5o <- sqrt((sum((test1$BerRating-pred.e)^2))/length(test1$BerRating))
rmse5o



##################################################################################
# Model 6 - Quasipoisson GLM, No County

## Standardised scale
# Fit model to training data
fit6 <- glm(BerRating ~ HouseType1 + Heating1 + Period1, family=quasipoisson(link="log"), data=train1)

# Predict BERs
pred6 <- predict(fit6,test1)
pred6.st <- (pred6-mean(pred6))/sd(pred6) 

# Calculate RMSE
rmse6 <- sqrt((sum((test.st-pred6.st)^2))/length(test.st))
rmse6

# Plot predictions against true values
plot(test.st,pred6.st, pch=20, main = "Model 6 - Standardised Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(-2.5,6), ylim=c(-2.5,6), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="red")
text(-1.5,5.9, labels="Corr = 0.707", cex=0.8)
lines(ksmooth(test.st,pred6.st, "normal", bandwidth=2), col="orange", lwd=2, )

plot(test1$BerRating,pred.e1, pch=20, main = "Model 6 - Original Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(0,1000), ylim=c(0,1000), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="green")
text(125,975, labels="Corr = 0.707", cex=0.8)
lines(ksmooth(test1$BerRating,pred.e1, "normal", bandwidth=8, n.points=10), col="light blue", lwd=2, )


# Calculate Correlation Coefficient 
cor(test1$BerRating,pred6)
cor(test.st,pred6.st)

##################################################################################
## Returned to original scale
pred.e1 <- exp(pred6)

rmse6o <- sqrt((sum((test1$BerRating-pred.e1)^2))/length(test1$BerRating))
rmse6o



##################################################################################
##################################################################################
# Model 7 - Gamma GLM, County included

## Standardised Results

# Fit model to training data
fit7 <- glm(BerRating ~ County1 + HouseType1 + Heating1 + Period1, family=Gamma(link="inverse"), data=train1)

# Predict BERs
pred7 <- predict(fit7,test1)
pred7.st <- (pred7-mean(pred7))/sd(pred7) 

# Calculate RMSE
rmse7 <- sqrt((sum((test.st-pred7.st)^2))/length(test.st))
rmse7

# Plot predictions against true values
plot(test.st,pred7.st, pch=20, main = "Model 7 - Standardised Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(-2.5,6), ylim=c(-2.5,6), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="red")
text(-1.5,5.9, labels="Corr = -0.677", cex=0.8)
lines(ksmooth(test.st,pred7.st, "normal", bandwidth=2), col="orange", lwd=2, )

plot(test1$BerRating,pred.inv, pch=20, main = "Model 7 - Original Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(0,1000), ylim=c(0,1000), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="green")
text(125,975, labels="Corr = 0.734", cex=0.8)
lines(ksmooth(test1$BerRating,pred.inv, "normal", bandwidth=8, n.points=10), col="light blue", lwd=2, )

# Calculate Correlation Coefficient 
cor(test1$BerRating,pred.inv)
cor(test.st,pred7.st)

##################################################################################
## Returned to original scale
pred.inv <- 1/pred7

rmse7o <- sqrt((sum((test1$BerRating-pred.inv)^2))/length(test1$BerRating))
rmse7o


##################################################################################
##################################################################################
# Model 8 - Gamma GLM, No County

# Fit model to training data
fit8 <- glm(BerRating ~ HouseType1 + Heating1 + Period1, family=Gamma(link="inverse"), data=train1)

# Predict BERs
pred8 <- predict(fit8,test1)
pred8.st <- (pred8-mean(pred8))/sd(pred8) 

# Calculate RMSE
rmse8 <- sqrt((sum((test.st-pred8.st)^2))/length(test.st))
rmse8

# Plot predictions against true values
plot(test.st,pred8.st, pch=20, main = "Model 8 - Standardised Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(-2.5,6), ylim=c(-2.5,6), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="red")
text(-1.5,5.9, labels="Corr = -0.674", cex=0.8)
lines(ksmooth(test.st,pred8.st, "normal", bandwidth=2), col="orange", lwd=2, )

plot(test1$BerRating, pred.inv1, pch=20, main = "Model 8 - Original Scale", xlab = "True BER Rating", ylab = "Predicted BER Rating", xlim=c(0,1000), ylim=c(0,1000), cex.main=0.95)
lines( par()$usr[1:2], par()$usr[3:4], lwd=2, col="green")
text(125,975, labels="Corr = 0.730", cex=0.8)
lines(ksmooth(test1$BerRating,pred.inv1, "normal", bandwidth=8, n.points=10), col="light blue", lwd=2, )


# Calculate Correlation Coefficient 
cor(test1$BerRating,pred.inv1)
cor(test.st,pred8.st)
##################################################################################
## Returned to original scale

pred.inv1 <- 1/pred8

rmse8o <- sqrt((sum((test1$BerRating-pred.inv1)^2))/length(test1$BerRating))
rmse8o

