
#---------------------------------------------------
# ANALYSIS OF DOT MOTION DISCRIMINATION EXPERIMENT
#---------------------------------------------------

# Reaction Time Paradigm
# Data: RT_results_dot_motion.csv


dane_1 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_0_1.csv")
dane_2 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_0_2.csv")

dane_a_1 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_06_1.csv")
dane_a_2 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_06_2.csv")

dane_b_1 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_08_1.csv")
dane_b_2 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_08_2.csv")

labels <- c(3.2, 6.4, 12.8, 25.6, 51.2)


#----------------------------------------------
# GRAPHIC PARAMETERS
#----------------------------------------------

osie <- 1.2
opis <- 1.2


#-----------------
# Without Alpha

dane <- merge(dane_1, dane_2, all.x = TRUE, all.y = TRUE)

selection <- (dane$time_50 != 0 & dane$time_50 >= 1000 & dane$time_50 <= 3500)
correct <- (dane$dec_50 == 1)
inputs <- dane$n_A
labels_alpha <- c(3.2, 6.4, 12.8, 25.6, 51.2)


coherence <- (inputs == 7.5) + 3.2*(inputs == 7.74) + 6.4*(inputs == 7.98) + 12.8*(inputs == 8.46) + 25.6*(inputs == 9.42) + 51.2*(inputs == 11.34)


correct_noalpha <- c(mean(correct[selection & coherence == 3.2]), 
                   mean(correct[selection & coherence == 6.4]), mean(correct[selection & coherence == 12.8]), 
                   mean(correct[selection & coherence == 25.6]), mean(correct[selection & coherence == 51.2]))

correct_noalpha

sd_correct_noalpha <- c(sd(correct[selection & coherence == 3.2]), 
                      sd(correct[selection & coherence == 6.4]), sd(correct[selection & coherence == 12.8]), 
                      sd(correct[selection & coherence == 25.6]), sd(correct[selection & coherence == 51.2]))
n_correct_noalpha <- 5000*c(mean(selection & coherence == 3.2), 
                          mean(selection & coherence == 6.4), mean(selection & coherence == 12.8), 
                          mean(selection & coherence == 25.6), mean(selection & coherence == 51.2))
(5000-sum(n_correct_noalpha))/5000

sd_correct_noalpha
se <- sd_correct_noalpha/n_correct_noalpha^0.5
se

#-----------------------

f <- function(x, a, b) {
  1 - 1/2*exp(-(x/b)^a)
}

correct_selected <- correct[selection]
coherence_selected <- coherence[selection]

fit <- nls(correct_selected ~ f(coherence_selected,a,b), start=list(a=1.2, b=10))
summary(fit)



#-----------------
# With Alpha

dane <- merge(dane_a_1, dane_a_2, all.x = TRUE, all.y = TRUE)

selection <- (dane$time_50 != 0 & dane$time_50 >= 1000 & dane$time_50 <= 3500)
correct <- (dane$dec_50 == 1)
inputs <- dane$n_A
labels_alpha <- c(3.2, 6.4, 12.8, 25.6, 51.2)


coherence <- (inputs == 7.5) + 3.2*(inputs == 7.74) + 6.4*(inputs == 7.98) + 12.8*(inputs == 8.46) + 25.6*(inputs == 9.42) + 51.2*(inputs == 11.34)


correct_alpha <- c(mean(correct[selection & coherence == 3.2]), 
                  mean(correct[selection & coherence == 6.4]), mean(correct[selection & coherence == 12.8]), 
                  mean(correct[selection & coherence == 25.6]), mean(correct[selection & coherence == 51.2]))

correct_alpha

sd_correct_alpha <- c(sd(correct[selection & coherence == 3.2]), 
                   sd(correct[selection & coherence == 6.4]), sd(correct[selection & coherence == 12.8]), 
                   sd(correct[selection & coherence == 25.6]), sd(correct[selection & coherence == 51.2]))
n_correct_alpha <- 5000*c(mean(selection & coherence == 3.2), 
                        mean(selection & coherence == 6.4), mean(selection & coherence == 12.8), 
                        mean(selection & coherence == 25.6), mean(selection & coherence == 51.2))
(5000-sum(n_correct_alpha))/5000

sd_correct_alpha
se <- sd_correct_alpha/n_correct_alpha^0.5
se

#-----------------------

f <- function(x, a, b) {
  1 - 1/2*exp(-(x/b)^a)
}

correct_selected <- correct[selection]
coherence_selected <- coherence[selection]

fit <- nls(correct_selected ~ f(coherence_selected,a,b), start=list(a=1.2, b=10))
summary(fit)


#-----------------
# With Alpha

dane <- merge(dane_b_1, dane_b_2, all.x = TRUE, all.y = TRUE)

selection <- (dane$time_50 != 0 & dane$time_50 >= 1000 & dane$time_50 <= 3500)
correct <- (dane$dec_50 == 1)
inputs <- dane$n_A
labels_alpha <- c(3.2, 6.4, 12.8, 25.6, 51.2)


coherence <- (inputs == 7.5) + 3.2*(inputs == 7.74) + 6.4*(inputs == 7.98) + 12.8*(inputs == 8.46) + 25.6*(inputs == 9.42) + 51.2*(inputs == 11.34)


correct_alpha_2 <- c(mean(correct[selection & coherence == 3.2]), 
                   mean(correct[selection & coherence == 6.4]), mean(correct[selection & coherence == 12.8]), 
                   mean(correct[selection & coherence == 25.6]), mean(correct[selection & coherence == 51.2]))

correct_alpha_2

sd_correct_alpha_2 <- c(sd(correct[selection & coherence == 3.2]), 
                      sd(correct[selection & coherence == 6.4]), sd(correct[selection & coherence == 12.8]), 
                      sd(correct[selection & coherence == 25.6]), sd(correct[selection & coherence == 51.2]))
n_correct_alpha_2 <- 5000*c(mean(selection & coherence == 3.2), 
                          mean(selection & coherence == 6.4), mean(selection & coherence == 12.8), 
                          mean(selection & coherence == 25.6), mean(selection & coherence == 51.2))
(5000-sum(n_correct_alpha_2))/5000

sd_correct_alpha_2
se <- sd_correct_alpha_2/n_correct_alpha_2^0.5
se

#-----------------------

f <- function(x, a, b) {
  1 - 1/2*exp(-(x/b)^a)
}

correct_selected <- correct[selection]
coherence_selected <- coherence[selection]

fit <- nls(correct_selected ~ f(coherence_selected,a,b), start=list(a=1.2, b=10))
summary(fit)


#Plot
kolor <- 1

plot(labels, correct_noalpha, log = "x", xlim = c(1, 100), ylim = c(0.5,1), xlab = "Coherence %", ylab = "Probability of Correct Decision", 
       pch = 19, cex.axis = osie, cex.lab = opis, cex = 1.2, col = kolor,
       main = "d                                                                                                       "
)

t <- 1:100

lines(t, 1*(1 - 1/2*exp(-((t/6)^1.7))), lty = 2)
lines(t, 1*(1 - 1/2*exp(-((t/15)^1.1))), lty = 5)

lines(t, 1*(1 - 1/2*exp(-((t/13.2)^1.20))), col = kolor)
lines(t, 1*(1 - 1/2*exp(-((t/9.2)^1.39))), col = kolor)
lines(t, 1*(1 - 1/2*exp(-((t/6.1)^1.30))), col = kolor)

points(labels_alpha, correct_alpha, pch = 17, cex = 1.2, col = kolor)
points(labels_alpha, correct_alpha_2, pch = 15, cex = 1.2, col = kolor)

#?pch

legend(7, 0.65, legend = c("Amplitude: 0.08", "Amplitude: 0.06", "No Oscillations"), 
       pch = c(15, 17, 19), col = c(1, 1, 1), lty = c(1,1,1), cex = 1.2, bty = "n")
legend(0.67, 1, legend = c("Experiments"), cex = 1.2, bty = "n")
legend(1, 0.95, legend = c("R&S", "S&N"),
       pch = c(NaN, NaN), lty = c(2,5), cex = 1.2, bty = "n")


#dev.off()



#--------------------------------
# Reaction Time


RT <- dane$time_50 - 1000

RT_correct <- c(mean(RT[correct & selection & coherence == 3.2]), 
                mean(RT[correct & selection & coherence == 6.4]), mean(RT[correct & selection & coherence == 12.8]), 
                mean(RT[correct & selection & coherence == 25.6]), mean(RT[correct & selection & coherence == 51.2]))

RT_error <- c(mean(RT[!correct & selection & coherence == 3.2]), 
              mean(RT[!correct & selection & coherence == 6.4]), mean(RT[!correct & selection & coherence == 12.8]), 
              mean(RT[!correct & selection & coherence == 25.6]), mean(RT[!correct & selection & coherence == 51.2]))

sd_correct <- c(sd(RT[correct & selection & coherence == 3.2]), 
                sd(RT[correct & selection & coherence == 6.4]), sd(RT[correct & selection & coherence == 12.8]), 
                sd(RT[correct & selection & coherence == 25.6]), sd(RT[correct & selection & coherence == 51.2]))

sd_error <- c(sd(RT[!correct & selection & coherence == 3.2]), 
              sd(RT[!correct & selection & coherence == 6.4]), sd(RT[!correct & selection & coherence == 12.8]), 
              sd(RT[!correct & selection & coherence == 25.6]), sd(RT[!correct & selection & coherence == 51.2]))

sd_correct
sd_error

n_sd_correct <- 5000*c(mean(correct & selection & coherence == 3.2), 
                  mean(correct & selection & coherence == 6.4), mean(correct & selection & coherence == 12.8), 
                  mean(correct & selection & coherence == 25.6), mean(correct & selection & coherence == 51.2))
n_sd_correct

n_sd_error <- 5000*c(mean(!correct & selection & coherence == 3.2), 
                        mean(!correct & selection & coherence == 6.4), mean(!correct & selection & coherence == 12.8), 
                        mean(!correct & selection & coherence == 25.6), mean(!correct & selection & coherence == 51.2))
n_sd_error

se_correct <- sd_correct/n_sd_correct^0.5
se_error <- sd_error/n_sd_error^0.5
se_correct
se_error


RT_exp_correct <- c(825.8, 806.4, 758.4, 674.9, 541.7, 432.2)
RT_exp_error <- c(NaN, 844.5, 831.3, 829.9, 736, NaN)

RT_error[4] <- NaN

#jpeg(filename <- "Figure_10b.jpg", width = 1800, height = 1800, res = 300)

plot(labels_alpha, RT_error, log = "x", type = "l", xlim = c(1, 100), ylim = c(0, 1000), xlab = "Coherence %", ylab = "Reaction Time (ms)", 
     pch = 19, cex.axis = osie, cex.lab = opis, cex = 1.5, 
     main = "d                                                                                                       "
)
points(labels_alpha, RT_correct, type = "l", cex = 1.5)
points(labels, RT_exp_correct, type = "l", lty = 2)
points(labels, RT_exp_error, type = "l", lty = 2)

#points(labels, RT_exp_correct, pch = 15, col = "grey", cex = 2)
#points(labels, RT_exp_error, pch = 0, col = "grey", cex = 2)
points(labels_alpha, RT_correct, pch = 15, cex = 1.2)
points(labels_alpha, RT_error, pch = 0, cex = 1.2)
legend(1, 400, legend = "Amplitude: 0.06", cex = 1.2, bty = "n")
legend(1.5, 300, legend = c("Correct Decisions", "Erroneous Decisions", "R&S Experiment"), pch = c(15, 0, NaN), lty = c(1,1,2), cex = 1.2, bty = "n")

#dev.off()

#RT_correct
#RT_error
#RT_all <- c(RT_correct, RT_error)

#RT_exp <- c(RT_exp_correct, RT_exp_error)

#RT_diff <- abs(RT_exp - RT_all)/RT_exp
#RT_diff

#mean(RT_diff, na.rm = TRUE)
#max(RT_diff, na.rm = TRUE)


