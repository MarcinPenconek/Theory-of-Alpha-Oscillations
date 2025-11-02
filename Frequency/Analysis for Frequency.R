
#--------------------
# Analysis of the impact of oscillation frequency on escape probability

dane <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Frequency/Escape_Time_07.csv")

alpha_freq <- dane$alpha_freq
which_wins <- dane$which_wins
bound_time <- dane$bound_time

Moving_Average <- function(x, s, t) {
  smoothing_kernel <- exp(-(1/s)^2*(log(x/alpha_freq))^2)
  value_at_x <- sum(smoothing_kernel*(which_wins == 0 | bound_time > t))
  normalization_at_x <- sum(smoothing_kernel)
  return(value_at_x/normalization_at_x)
}

t <- 60000
s <- 0.15
x <- 10

Moving_Average(x, s, t)
smoothing_kernel <- exp(-(1/s)^2*(log(x/alpha_freq))^2)
plot(alpha_freq, smoothing_kernel)

sum(smoothing_kernel > 0.15)
exp(-(1/s)^2*(log(10/8))^2)
exp(-(1/s)^2*(log(10/12))^2)

max(alpha_freq[which_wins == -1 | which_wins == 1])

#-------------
# Analysis


Moving_Average <- function(x, s, t) {
  smoothing_kernel <- exp(-(1/s)^2*(log(x/alpha_freq))^2)
  value_at_x <- sum(smoothing_kernel*(which_wins == 0 | bound_time > t))
  normalization_at_x <- sum(smoothing_kernel)
  return(value_at_x/normalization_at_x)
}

b_Moving_Average <- function(x, s, t) {
  smoothing_kernel <- exp(-(1/s)^2*(log(x/b_alpha_freq))^2)
  value_at_x <- sum(smoothing_kernel*(b_which_wins == 0 | b_bound_time > t))
  normalization_at_x <- sum(smoothing_kernel)
  return(value_at_x/normalization_at_x)
}

t <- 60000
s <- 0.15

freq_points <- 110:300/100
freq_vector <- exp(freq_points)
stable_at_freq <- numeric(191)

for(f in 110:300) {
  stable_at_freq[f - 109] <- Moving_Average(exp(f/100), s, t)
  
}


#--------------
# bootstrap

data_size <- length(alpha_freq)

b_freq_points <- 11:30/10
b_freq_vector <- exp(b_freq_points)
b_stable_at_freq <- numeric(20)

no_boots <- 1000
stab_matrix <- matrix(NA, nrow = no_boots, ncol = 20)

set.seed(1234)

for(i in 1:no_boots) {
  index <- sample(1:data_size, data_size, replace=TRUE)
  b_alpha_freq <- alpha_freq[index]
  b_which_wins <- which_wins[index]
  b_bound_time <- bound_time[index]
  
  for(f in 11:30) {
    b_stable_at_freq[f - 10] <- b_Moving_Average(exp(f/10), s, t)
  }
  stab_matrix[i, ] <- b_stable_at_freq
}

up_stable <- numeric(20)
down_stable <- numeric(20)

for(f in 11:30) {
  up_stable[f - 10] <- quantile(stab_matrix[ , f - 10], probs = 0.975)
  down_stable[f - 10] <- quantile(stab_matrix[ , f - 10], probs = 0.025)
}

#stable_at_freq
up_stable
down_stable

#--------
# Wykres

opis <- 1.2

plot(freq_vector, 1-stable_at_freq, type ="l", log = "x", cex.lab = opis, cex.axis = opis, ylim = c(0,1), xlim = c(3,33), 
     xlab = "Frequency of Oscillations (3-33 Hz)", ylab = "Escape Probability", lwd = 3, 
     main = "a                                                                                                       "
)

#polygon(c(8, 12, 12, 8), c(-0.1, -0.1, 1.1, 1.1), col = "pink")

for(f in 11:29) {
    polygon(c(exp(f/10), exp((f+1)/10), exp((f+1)/10), exp(f/10)), 
            c(1-up_stable[f -10], 1-up_stable[f-9], 1-down_stable[f-9], 1-down_stable[f-10]), 
            angle = 45, col = "light grey", border = NA)
}

abline(v = 8, lty = 2)
abline(v = 12, lty = 2)

lines(freq_vector, 1- stable_at_freq, lwd = 3)


legend(3, 1, c("Escape before 60 s", "(amplitude of oscillations: 0.07)"), lwd = c(3, NaN), cex = opis, bty = "n")
legend(3, 0.8, "95% CI", lwd = 10, col = "light grey", cex = opis, bty = "n")


#--------------------
# Analysis of the impact of oscillation frequency on no response

dane_1 <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Frequency/Stimulus_with_Random_Freq_07_1.csv")
dane_2 <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Frequency/Stimulus_with_Random_Freq_07_2.csv")

dec_50 <- c(dane_1$dec_50, dane_2$dec_50)
time_50 <- c(dane_1$time_50, dane_2$time_50)
frequency <- c(dane_1$alpha_freq, dane_2$alpha_freq)
input_A <- c(dane_1$n_A, dane_2$n_A)

s <- 0.15

i_Moving_Average <- function(x, s) {
  smoothing_kernel <- exp(-(1/s)^2*(log(x/frequency[selection]))^2)
  value_at_x <- sum(smoothing_kernel*non_decisions_tl[selection])
  normalization_at_x <- sum(smoothing_kernel)
  return(value_at_x/normalization_at_x)
}

non_decisions <- (dec_50 == 0)
RTs <- time_50

time_limit <- 3500
no_early_convergence <- (RTs > 1000 | RTs == 0)
sum(no_early_convergence)

non_decisions_tl <- (non_decisions & no_early_convergence) | (RTs > time_limit)

freq_points <- 160:350/100
freq_vector <- exp(freq_points)
no_response <- matrix(NA, nrow = 5, ncol = 191)

for(l in 1:5) {
  if(l == 1 ) {n_A <- 7.74}
  if(l == 2 ) {n_A <- 7.98}
  if(l == 3 ) {n_A <- 8.46}
  if(l == 4 ) {n_A <- 9.42}
  if(l == 5 ) {n_A <- 11.34}
  selection <- (input_A == n_A)

  for(f in 160:350) {
    no_response[l, f - 159] <- i_Moving_Average(exp(f/100), s)
  }
}

#no_response

#--------------
# bootstrap

bi_Moving_Average <- function(x, s) {
  smoothing_kernel <- exp(-(1/s)^2*(log(x/b_frequency))^2)
  value_at_x <- sum(smoothing_kernel*b_non_decisions)
  normalization_at_x <- sum(smoothing_kernel)
  return(value_at_x/normalization_at_x)
}


data_size <- length(input_A[selection])
data_size

b_freq_points <- 16:35/10
b_freq_vector <- exp(b_freq_points)
b_stable_at_freq <- numeric(20)

no_boots <- 1000
n_A <- 0
freq_point <- 0
estimate <- 0

boot_results <- data.frame(n_A, freq_point, estimate)

set.seed(1234)

for(l in 1:5) {
  if(l == 1 ) {n_A <- 7.74}
  if(l == 2 ) {n_A <- 7.98}
  if(l == 3 ) {n_A <- 8.46}
  if(l == 4 ) {n_A <- 9.42}
  if(l == 5 ) {n_A <- 11.34}
  selection <- (input_A == n_A)
 
  l_non_decisions <- (dec_50[selection] == 0)
  l_RTs <- time_50[selection]
  
  time_limit <- 3500
  no_early_convergence <- (l_RTs > 1000 | l_RTs == 0)
  
  l_non_decisions_tl <- (l_non_decisions & no_early_convergence) | (l_RTs > time_limit)
  l_frequency <- frequency[selection]
  
  for(i in 1:no_boots) {
    index <- sample(1:data_size, data_size, replace=TRUE)
    b_non_decisions <- l_non_decisions[index]
    b_frequency <- l_frequency[index]

    for(f in 16:35) {
      boot_results[20*no_boots*(l-1) + 20*(i-1) + (f-15), ] <- c(n_A, exp(f/10), bi_Moving_Average(exp(f/10), s))
    }
  }
} 

up_matrix <- matrix(NA, nrow = 5, ncol = 20)
down_matrix <- matrix(NA, nrow = 5, ncol = 20)

for(l in 1:5) {
  if(l == 1 ) {n_A <- 7.74}
  if(l == 2 ) {n_A <- 7.98}
  if(l == 3 ) {n_A <- 8.46}
  if(l == 4 ) {n_A <- 9.42}
  if(l == 5 ) {n_A <- 11.34}
  selection <- (boot_results == n_A)
  l_estimate <- boot_results$estimate[selection]
  l_freq <- boot_results$freq_point[selection]

  for(f in 16:35) {
    f_estimate <- l_estimate[l_freq == exp(f/10)]
    up_matrix[l, f-15] <- quantile(f_estimate, probs = 0.975)
    down_matrix[l, f-15] <- quantile(f_estimate, probs = 0.025)
  }
}

up_matrix
down_matrix

#--------
# Wykres

opis <- 1.2
kolor <- 1

plot(freq_vector, no_response[1, ], type ="l", log = "x", cex.lab = opis, cex.axis = opis, ylim = c(0,1), xlim = c(3,33), 
     xlab = "Frequency of Oscillations (3-33 Hz)", ylab = "No Response Probability", lwd = 1, 
     main = "b                                                                                                       "
)


for(l in 1:5) {
  for(f in 16:34) {
    polygon(c(exp(f/10), exp((f+1)/10), exp((f+1)/10), exp(f/10)), 
            c(up_matrix[l, f -15], up_matrix[l, f -14], down_matrix[l, f -14], down_matrix[l, f -15]), 
            angle = 45, col = "light grey", border = NA)
  }
}



abline(v = 8, lty = 2)
abline(v = 12, lty = 2)

for(i in 1:5) {
  lines(freq_vector, no_response[i, ], lwd = i, col = kolor)
}

legend(3, 1, lwd = c(1, 2, 3, 4, 5), c("Coherence: 3.2%", "6.4%", "12.8%", "25.6%", "51.2%"), 
       col = kolor, cex = opis, bty = "n")
legend(3, 0.5, lwd = 10, "95% CI", col = "light grey", cex = opis, bty = "n")


#-------------
# KONIEC

