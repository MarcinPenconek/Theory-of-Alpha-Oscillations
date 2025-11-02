
dane_0 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_0_1.csv")
dane_1 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_01_1.csv")
dane_2 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_02_1.csv")
dane_3 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_03_1.csv")
dane_4 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_04_1.csv")
dane_5 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_05_1.csv")
dane_6 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_06_1.csv")
dane_7 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_07_1.csv")
dane_8 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_08_1.csv")
dane_9 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_09_1.csv")
dane_10 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_10_1.csv")

dane_20 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_0_2.csv")
dane_21 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_01_2.csv")
dane_22 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_02_2.csv")
dane_23 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_03_2.csv")
dane_24 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_04_2.csv")
dane_25 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_05_2.csv")
dane_26 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_06_2.csv")
dane_27 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_07_2.csv")
dane_28 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_08_2.csv")
dane_29 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_09_2.csv")
dane_30 <- read.csv2("~/Marcin/Studia/Dysertacja/Alpha Oscillations/Stimulus_with_Random_Alpha_10_2.csv")

correct <- c(dane_0$dec_50 == 1, dane_1$dec_50 == 1, dane_2$dec_50 == 1, 
             dane_3$dec_50 == 1, dane_4$dec_50 == 1, dane_5$dec_50 == 1, 
             dane_6$dec_50 == 1, dane_7$dec_50 == 1, dane_8$dec_50 == 1, 
             dane_9$dec_50 == 1, dane_10$dec_50 == 1, 
             dane_20$dec_50 == 1, dane_21$dec_50 == 1, dane_22$dec_50 == 1, 
             dane_23$dec_50 == 1, dane_24$dec_50 == 1, dane_25$dec_50 == 1, 
             dane_26$dec_50 == 1, dane_27$dec_50 == 1, dane_28$dec_50 == 1, 
             dane_29$dec_50 == 1, dane_30$dec_50 == 1)

errors <- c(dane_0$dec_50 == -1, dane_1$dec_50 == -1, dane_2$dec_50 == -1, 
             dane_3$dec_50 == -1, dane_4$dec_50 == -1, dane_5$dec_50 == -1, 
             dane_6$dec_50 == -1, dane_7$dec_50 == -1, dane_8$dec_50 == -1, 
             dane_9$dec_50 == -1, dane_10$dec_50 == -1, 
             dane_20$dec_50 == -1, dane_21$dec_50 == -1, dane_22$dec_50 == -1, 
             dane_23$dec_50 == -1, dane_24$dec_50 == -1, dane_25$dec_50 == -1, 
             dane_26$dec_50 == -1, dane_27$dec_50 == -1, dane_28$dec_50 == -1, 
             dane_29$dec_50 == -1, dane_30$dec_50 == -1)

non_decisions <- c(dane_0$dec_50 == 0, dane_1$dec_50 == 0, dane_2$dec_50 == 0, 
                   dane_3$dec_50 == 0, dane_4$dec_50 == 0, dane_5$dec_50 == 0, 
                   dane_6$dec_50 == 0, dane_7$dec_50 == 0, dane_8$dec_50 == 0, 
                   dane_9$dec_50 == 0, dane_10$dec_50 == 0, 
                   dane_20$dec_50 == 0, dane_21$dec_50 == 0, dane_22$dec_50 == 0, 
                   dane_23$dec_50 == 0, dane_24$dec_50 == 0, dane_25$dec_50 == 0, 
                   dane_26$dec_50 == 0, dane_27$dec_50 == 0, dane_28$dec_50 == 0, 
                   dane_29$dec_50 == 0, dane_30$dec_50 == 0)

RTs <- c(dane_0$time_50, dane_1$time_50, dane_2$time_50, 
         dane_3$time_50, dane_4$time_50, dane_5$time_50,
         dane_6$time_50, dane_7$time_50, dane_8$time_50,
         dane_9$time_50, dane_10$time_50, 
         dane_20$time_50, dane_21$time_50, dane_22$time_50, 
         dane_23$time_50, dane_24$time_50, dane_25$time_50,
         dane_26$time_50, dane_27$time_50, dane_28$time_50,
         dane_29$time_50, dane_30$time_50)

time_limit <- 3500

no_early_convergence <- (RTs > 1000 | RTs == 0)
  
correct_before_tl <- correct & no_early_convergence & (RTs <= time_limit)
errors_before_tl <- errors & no_early_convergence & (RTs <= time_limit)
non_decisions_tl <- (non_decisions & no_early_convergence) | (RTs > time_limit)

alpha <- c(dane_0$amplitude, dane_1$amplitude, dane_2$amplitude, 
           dane_3$amplitude, dane_4$amplitude, dane_5$amplitude,  
           dane_6$amplitude, dane_7$amplitude, dane_8$amplitude,  
           dane_9$amplitude, dane_10$amplitude, 
           dane_20$amplitude, dane_21$amplitude, dane_22$amplitude, 
           dane_23$amplitude, dane_24$amplitude, dane_25$amplitude,  
           dane_26$amplitude, dane_27$amplitude, dane_28$amplitude,  
           dane_29$amplitude, dane_30$amplitude)

input_A <- c(dane_0$n_A, dane_1$n_A, dane_2$n_A, 
            dane_3$n_A, dane_4$n_A, dane_5$n_A,  
            dane_6$n_A, dane_7$n_A, dane_8$n_A, 
            dane_9$n_A, dane_10$n_A, 
            dane_20$n_A, dane_21$n_A, dane_22$n_A, 
            dane_23$n_A, dane_24$n_A, dane_25$n_A,  
            dane_26$n_A, dane_27$n_A, dane_28$n_A, 
            dane_29$n_A, dane_30$n_A)


correct_matrix <- matrix(NA, nrow = 5, ncol = 11)
sdc_matrix <- matrix(NA, nrow = 5, ncol = 11)

errors_matrix <- matrix(NA, nrow = 5, ncol = 11)
sde_matrix <- matrix(NA, nrow = 5, ncol = 11)

nd_matrix <- matrix(NA, nrow = 5, ncol = 11)
sdnd_matrix <- matrix(NA, nrow = 5, ncol = 11)

for(l in 1:5) {
  if(l == 1 ) {n_A <- 7.74}
  if(l == 2 ) {n_A <- 7.98}
  if(l == 3 ) {n_A <- 8.46}
  if(l == 4 ) {n_A <- 9.42}
  if(l == 5 ) {n_A <- 11.34}
  for(a in 0:10) {
    selection <- (alpha == a/100) & (input_A == n_A)
    correct_matrix[l, a+1] <- mean(correct_before_tl[selection])
    sdc_matrix[l, a+1] <- sd(correct_before_tl[selection])
    errors_matrix[l, a+1] <- mean(errors_before_tl[selection])
    sde_matrix[l, a+1] <- sd(errors_before_tl[selection])
    nd_matrix[l, a+1] <- mean(non_decisions_tl[selection])
    sdnd_matrix[l, a+1] <- sd(non_decisions_tl[selection])
    
  }
}

correct_matrix
data_size <- length(correct)

#------------------------
# bootstrap

set.seed(1234)

dec_taken <- RTs > 0

boot_input_A <- 0
boot_alpha <- 0
boot_correct <- 0
boot_errors <- 0
boot_nd <- 0
boot_RTs <- 0

all_boot <- data.frame(boot_input_A, boot_alpha, boot_correct, boot_errors, boot_nd, boot_RTs)

for(i in 1:1000) {
  index <- sample(1:data_size, data_size, replace=TRUE)
  b_correct <- correct[index]
  b_errors <- errors[index]
  b_non_decisions <- non_decisions[index]
  b_RTs <- RTs[index]
  b_input_A <- input_A[index]
  b_alpha <- alpha[index]
  b_dec <- dec_taken[index]
  b_nec <- no_early_convergence[index]
  
  b_correct_btl <- b_correct & b_nec & (b_RTs <= time_limit)
  b_errors_btl <- b_errors & b_nec & (b_RTs <= time_limit)
  b_nd_btl <- (b_non_decisions & b_nec) | (b_RTs > time_limit)

  b_RTs_btl <- b_RTs * b_dec * b_nec - 1000
  
  for(l in 1:5) {
    if(l == 1 ) {n_A <- 7.74}
    if(l == 2 ) {n_A <- 7.98}
    if(l == 3 ) {n_A <- 8.46}
    if(l == 4 ) {n_A <- 9.42}
    if(l == 5 ) {n_A <- 11.34}
    for(a in 0:10) {
      selection <- (b_alpha == a/100) & (b_input_A == n_A)
      boot_input_A <- n_A
      boot_alpha <- a/100
      boot_correct <- mean(b_correct_btl[selection])
      boot_errors <- mean(b_errors_btl[selection])
      boot_nd <- mean(b_nd_btl[selection])
      boot_RTs <- mean(b_RTs_btl[selection & b_dec])
 
      all_boot[1000*(l-1) + 5000*a + i, ] <- c(boot_input_A, boot_alpha, boot_correct, boot_errors, boot_nd, boot_RTs)
    }
  }

}

correct_up_matrix <- matrix(NA, nrow = 5, ncol = 11)
correct_down_matrix <- matrix(NA, nrow = 5, ncol = 11)

errors_up_matrix <- matrix(NA, nrow = 5, ncol = 11)
errors_down_matrix <- matrix(NA, nrow = 5, ncol = 11)

nd_up_matrix <- matrix(NA, nrow = 5, ncol = 11)
nd_down_matrix <- matrix(NA, nrow = 5, ncol = 11)

RTs_up_matrix <- matrix(NA, nrow = 5, ncol = 11)
RTs_down_matrix <- matrix(NA, nrow = 5, ncol = 11)

for(l in 1:5) {
  if(l == 1 ) {n_A <- 7.74}
  if(l == 2 ) {n_A <- 7.98}
  if(l == 3 ) {n_A <- 8.46}
  if(l == 4 ) {n_A <- 9.42}
  if(l == 5 ) {n_A <- 11.34}
  for(a in 1:11) {
    matrix_temp <- (all_boot$boot_alpha == (a-1)/100) & (all_boot$boot_input_A == n_A)
    
    correct_down_matrix[l, a] <- quantile(all_boot$boot_correct[matrix_temp], probs = 0.025)
    correct_up_matrix[l, a] <- quantile(all_boot$boot_correct[matrix_temp], probs = 0.975)
    
    errors_down_matrix[l, a] <- quantile(all_boot$boot_errors[matrix_temp], probs = 0.025)
    errors_up_matrix[l, a] <- quantile(all_boot$boot_errors[matrix_temp], probs = 0.975)
    
    nd_down_matrix[l, a] <- quantile(all_boot$boot_nd[matrix_temp], probs = 0.025)
    nd_up_matrix[l, a] <- quantile(all_boot$boot_nd[matrix_temp], probs = 0.975)
    
    RTs_down_matrix[l, a] <- quantile(all_boot$boot_RTs[matrix_temp], probs = 0.025)
    RTs_up_matrix[l, a] <- quantile(all_boot$boot_RTs[matrix_temp], probs = 0.975)
  }
}

correct_down_matrix
correct_up_matrix



#------------------------
# Figures
#------------------------

opis <- 1.2

plot(0:10/100, 100*correct_matrix[5, ], type ="l", xlim = c(0,0.1), ylim = c(0,100), col = "blue",
     xlab = "Amplitude of Alpha Oscillations (8-12 Hz)", ylab = "Correct Decisions (%)", cex.lab = opis, cex.axis = opis, 
     main = "a                                                                                                       "
)

#polygon(c(0.07, 0.08, 0.08, 0.07), c(-10,-10,110,110), angle = 45, col = "light grey", border = NA)


for(a in 0:9) {
  for(l in 1:5) {
    polygon(c(a/100, (a+1)/100, (a+1)/100, a/100), c(100*correct_down_matrix[l, a+1],100*correct_down_matrix[l, a+2],
                                 100*correct_up_matrix[l, a+2],100*correct_up_matrix[l, a+1]), 
            angle = 45, col = "light blue", border = NA)
  }
}

#dot motion coherence levels: 3.2%, 6.4%, 12.8%, 25.6%, 51.2%

legend(0, 45, lwd = c(1, 2, 3, 4, 5), c("Coherence: 3.2%", "6.4%", "12.8%", "25.6%", "51.2%"), 
       col = "blue", cex = opis, bty = "n")
legend(0.05, 14, lwd = 10, "95% CI", col = "light blue", cex = opis, bty = "n")

for(l in 1:5) {
  lines(0:10/100, 100*correct_matrix[l, ], col = "blue", lwd = l)
}

#--------------
# Errors


plot(0:10/100, 100*errors_matrix[5, ], type ="l", xlim = c(0,0.1), ylim = c(0,100), col = "red",
     xlab = "Amplitude of Alpha Oscillations (8-12 Hz)", ylab = "Erroneous Decisions (%)", cex.lab = opis, cex.axis = opis, 
     main = "b                                                                                                       "
)

for(a in 0:9) {
  for(l in 1:5) {
    polygon(c(a/100, (a+1)/100, (a+1)/100, a/100), c(100*errors_down_matrix[l, a+1],100*errors_down_matrix[l, a+2],
                                                     100*errors_up_matrix[l, a+2],100*errors_up_matrix[l, a+1]), 
            angle = 45, col = "pink", border = NA)
  }
}


#dot motion coherence levels: 3.2%, 6.4%, 12.8%, 25.6%, 51.2%

legend(0, 100, lwd = c(1, 2, 3, 4, 5), c("Coherence: 3.2%", "6.4%", "12.8%", "25.6%", "51.2%"), 
       col = "red", cex = opis, bty = "n")
legend(0.05, 69, lwd = 10, "95% CI", col = "pink", cex = opis, bty ="n")


for(l in 1:5) {
  lines(0:10/100, 100*errors_matrix[l, ], col = "red", lwd = l)
}


#-------------
# No Response

kolor <- "dark grey"
kolor <- 1
#kolor <- "purple"
#kolor <- c(1, 1, 1, 1, 1)

plot(0:10/100, 100*nd_matrix[5, ], type ="l", xlim = c(0,0.1), ylim = c(0,100), 
     xlab = "Amplitude of Alpha Oscillations (8-12 Hz)", ylab = "No Response (%)", cex.lab = opis, cex.axis = opis, 
     main = "c                                                                                                       "
)

#polygon(c(0.07, 0.08, 0.08, 0.07), c(-10,-10,110,110), angle = 45, col = "light grey", border = NA)

for(a in 0:9) {
  for(l in 1:5) {
    polygon(c(a/100, (a+1)/100, (a+1)/100, a/100), c(100*nd_down_matrix[l, a+1],100*nd_down_matrix[l, a+2],
                                                     100*nd_up_matrix[l, a+2],100*nd_up_matrix[l, a+1]), 
            angle = 45, col = "light grey", border = NA)
  }
}


#dot motion coherence levels: 3.2%, 6.4%, 12.8%, 25.6%, 51.2%

legend(0, 100, lwd = c(1, 2, 3, 4, 5), c("Coherence: 3.2%", "6.4%", "12.8%", "25.6%", "51.2%"), 
       col = kolor, cex = opis, bty = "n")
legend(0, 20, lwd = 10, "95% CI", col = "light grey", cex = opis, bty = "n")



for(l in 1:5) {
  lines(0:10/100, 100*nd_matrix[l, ], col = kolor, lwd = l)
}

#---------------------
# Regression

library(oglmx)

reasonable_amplitudes <- (alpha <= 0.07)
sum(reasonable_amplitudes)

d_lev <- 5

if(d_lev == 1 ) {n_A <- 7.74}
if(d_lev == 2 ) {n_A <- 7.98}
if(d_lev == 3 ) {n_A <- 8.46}
if(d_lev == 4 ) {n_A <- 9.42}
if(d_lev == 5 ) {n_A <- 11.34}

difficulty_selection <- (input_A == n_A)
time_selection <- time_less_tl

correct_selected <- correct[reasonable_amplitudes & difficulty_selection & time_selection]
amplitude <- alpha[reasonable_amplitudes & difficulty_selection & time_selection]
equation <- correct_selected ~ amplitude

correct_model <- probit.reg(equation)
summary(correct_model)


#------------------------
# Reaction Time


dec_taken <- RTs > 0

RTs_before_tl <- RTs * dec_taken * no_early_convergence - 1000
time_selection <- dec_taken & no_early_convergence


time_matrix <- matrix(NA, nrow = 5, ncol = 11)
sd_time_matrix <- matrix(NA, nrow = 5, ncol = 11)
n_time_matrix <- matrix(NA, nrow = 5, ncol = 11)

for(l in 1:5) {
  if(l == 1 ) {n_A <- 7.74}
  if(l == 2 ) {n_A <- 7.98}
  if(l == 3 ) {n_A <- 8.46}
  if(l == 4 ) {n_A <- 9.42}
  if(l == 5 ) {n_A <- 11.34}
  for(a in 0:9) {
    selection <- (alpha == a/100) & (input_A == n_A)
    time_matrix[l, a+1] <- mean(RTs_before_tl[selection & time_selection])
    sd_time_matrix[l, a+1] <- sd(RTs_before_tl[selection & time_selection])
    n_time_matrix[l, a+1] <- sum(selection & time_selection)
  }
}

time_matrix


# Non-decisions (%) - change range in for a in 0:10

100*(1000-n_time_matrix)/1000

#----------

kolor = 1

plot(0:10/100, time_matrix[5, ], type ="l", xlim = c(0,0.1), ylim = c(0,2000), col = kolor, 
     xlab = "Amplitude of Alpha Oscillations (8-12 Hz)", ylab = "Reaction Time (ms)", cex.lab = opis, cex.axis = opis, 
     main = "e                                                                                                       "
)

for(a in 0:8) {
  for(l in 1:5) {
    polygon(c(a/100, (a+1)/100, (a+1)/100, a/100), c(RTs_down_matrix[l, a+1],RTs_down_matrix[l, a+2],
                                                     RTs_up_matrix[l, a+2],RTs_up_matrix[l, a+1]), 
            angle = 45, col = "light grey", border = NA)
  }
}
#dot motion coherence levels: 3.2%, 6.4%, 12.8%, 25.6%, 51.2%

legend(0, 2000, lwd = c(1, 2, 3, 4, 5), c("Coherence: 3.2%", "6.4%", "12.8%", "25.6%", "51.2%"), 
       col = kolor, cex = opis, bty = "n")
legend(0.06, 300, lwd = 10, "95% CI", col = "light grey", cex = opis, bty = "n")


for(l in 1:5) {
  lines(0:10/100, time_matrix[l, ], col = kolor, lwd = l)
}

RTs_down_matrix
RTs_up_matrix

#---------------------
# Regression

reasonable_amplitudes <- (alpha <= 0.07)
d_lev <- 5

    if(d_lev == 1 ) {n_A <- 7.74}
    if(d_lev == 2 ) {n_A <- 7.98}
    if(d_lev == 3 ) {n_A <- 8.46}
    if(d_lev == 4 ) {n_A <- 9.42}
    if(d_lev == 5 ) {n_A <- 11.34}

difficulty_selection <- (input_A == n_A)

RTs_selected <- RTs_before_tl[reasonable_amplitudes & difficulty_selection & time_selection]
amplitude <- alpha[reasonable_amplitudes & difficulty_selection & time_selection]
equation <- RTs_selected ~ amplitude

RT_model <- lm(equation)
summary(RT_model)

