#-------------------------------------------------------------#
#                  Neural Network Decison Model               #
#                        Marcin Penconek                      #
#-------------------------------------------------------------#


#-----------------------------------------------

dane_1 <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Escape Time from Resting State/Escape_Time_w_Alpha_1.csv")
dane_2 <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Escape Time from Resting State/Escape_Time_w_Alpha_2.csv")
dane_3 <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Escape Time from Resting State/Escape_Time_w_Alpha_3.csv")
dane_4 <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Escape Time from Resting State/Escape_Time_w_Alpha_4.csv")
dane_5 <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Escape Time from Resting State/Escape_Time_w_Alpha_5.csv")

d_amplitude <- c(dane_1$amplitude, dane_2$amplitude, dane_3$amplitude, dane_4$amplitude, dane_5$amplitude)
d_which_wins <- c(dane_1$which_wins, dane_2$which_wins, dane_3$which_wins, dane_4$which_wins, dane_5$which_wins)
d_bound_time <- c(dane_1$bound_time, dane_2$bound_time, dane_3$bound_time, dane_4$bound_time, dane_5$bound_time)

mean_stable <- numeric(11)

Calculate_mean_stable <- function(am, w_w, b_t, time_limit) {
  for(a in 0:10) {
    selection <- am == a*0.01
    stable <- selection & ((w_w == 0) | (b_t > time_limit))
    mean_stable[a+1] <- sum(stable)/sum(selection)
  }
  return(mean_stable)
}



#---------------------
# Bootstrap

data_size <- length(d_amplitude)

matrix_60 <- matrix(NA, nrow = 1000, ncol = 11)
matrix_30 <- matrix(NA, nrow = 1000, ncol = 11)
matrix_15 <- matrix(NA, nrow = 1000, ncol = 11)

for(i in 1:1000) {
  index <- sample(1:data_size, data_size, replace=TRUE)
  b_amplitude <- d_amplitude[index]
  b_which_wins <- d_which_wins[index]
  b_bound_time <- d_bound_time[index]

  matrix_60[i, ] <- Calculate_mean_stable(b_amplitude, b_which_wins, b_bound_time, 60000)
  matrix_30[i, ] <- Calculate_mean_stable(b_amplitude, b_which_wins, b_bound_time, 30000)
  matrix_15[i, ] <- Calculate_mean_stable(b_amplitude, b_which_wins, b_bound_time, 15000)
  
}

conf_inter <- matrix(NA, nrow = 6, ncol = 11)

for(j in 1:11) {
  conf_inter[1, j] <- quantile(matrix_60[ ,j], probs = 0.025) 
  conf_inter[2, j] <- quantile(matrix_60[ ,j], probs = 0.975)
  conf_inter[3, j] <- quantile(matrix_30[ ,j], probs = 0.025) 
  conf_inter[4, j] <- quantile(matrix_30[ ,j], probs = 0.975)
  conf_inter[5, j] <- quantile(matrix_15[ ,j], probs = 0.025) 
  conf_inter[6, j] <- quantile(matrix_15[ ,j], probs = 0.975)
  
}

opis <- 1.2
amplitude_l <- 0:10/100

mean_stable_60 <- Calculate_mean_stable(d_amplitude, d_which_wins, d_bound_time, 60000)

plot(amplitude_l, 1-mean_stable_60, type = "p", cex = opis, pch = 15, lwd = 1, xlim = c(0,0.1), ylim = c(0,1), 
     xlab = "Amplitude of Alpha Oscillations (8-12 Hz)", ylab = "Escape Probability", cex.lab = opis, cex.axis = opis, 
     main = "b                                                                                                       "
)

#for(a in 0:9) {
#  for(l in 1:3) {
#    polygon(c(a/100, (a+1)/100, (a+1)/100, a/100), c(1-conf_inter[2*l-1, a+1],1-conf_inter[2*l-1, a+2],
#                                                     1-conf_inter[2*l, a+2],1-conf_inter[2*l, a+1]), 
#            angle = 45, col = "light grey", border = NA)
#  }
#}

for(a in 0:10) {
  lines(c(a/100, a/100), c(1-conf_inter[1,a+1], 1-conf_inter[2,a+1]))
  lines(c(a/100, a/100), c(1-conf_inter[3,a+1], 1-conf_inter[4,a+1]))
  lines(c(a/100, a/100), c(1-conf_inter[5,a+1], 1-conf_inter[6,a+1]))
}

points(amplitude_l, (1-conf_inter[1, ]), pch = 45)
points(amplitude_l, (1-conf_inter[2, ]), pch = 45)
points(amplitude_l, (1-conf_inter[3, ]), pch = 45)
points(amplitude_l, (1-conf_inter[4, ]), pch = 45)
points(amplitude_l, (1-conf_inter[5, ]), pch = 45)
points(amplitude_l, (1-conf_inter[6, ]), pch = 45)


points(amplitude_l, 1-mean_stable_60, pch = 15, cex = opis)
lines(amplitude_l, 1-mean_stable_60, lty = 3)

mean_stable_30 <- Calculate_mean_stable(d_amplitude, d_which_wins, d_bound_time, 30000)

points(amplitude_l, 1-mean_stable_30, pch = 16, cex = opis)
lines(amplitude_l, 1-mean_stable_30, lty = 3)

mean_stable_15 <- Calculate_mean_stable(d_amplitude, d_which_wins, d_bound_time, 15000)

points(amplitude_l, 1-mean_stable_15, pch = 17, cex = opis)
lines(amplitude_l, 1-mean_stable_15, lty = 3)

legend(0.05, 0.9, "Escape before:", cex = opis, bty = "n")
legend(0.06, 0.8, pch = c(15,16,17), lty = 2, c("60 s", "30 s", "15 s"), cex = opis, bty = "n")
#legend(0.0565, 0.15, lwd = 10, "95% CI", col = "grey", cex = opis, bty = "n")
legend(0.053, 0.5, "+/-  95% CI", cex = opis, bty = "n")


1-mean_stable_60
1-mean_stable_30
1-mean_stable_15
1-conf_inter

median_escape <- d_bound_time[d_amplitude == 0]
median_escape[median_escape == 0] <- 60000
median_escape
median(median_escape)/1000

mean_stable_40 <- Calculate_mean_stable(d_amplitude, d_which_wins, d_bound_time, 40000)
1-mean_stable_40

#---------------------

opis <- 1.2
kolor <- c("light grey",1 , 1, 1, 1, 1, 1)
grubosc <- c(5, 1, 1.5, 2, 3, 4, 5)

termination_time <- d_bound_time

t <- 1:60000
selection <- d_amplitude == 0 

liczba <- numeric(60000)
for(i in 1:60000) {
  liczba[i] <- (sum(termination_time < i & termination_time > 0 & selection))/sum(selection)
}
plot(t/1000, liczba, type = "l", col = kolor[1], lwd = grubosc[1], xlim = c(0,60), ylim = c(0,1), 
     xlab = "Time (s)", ylab = "Escape Probability", cex.lab = opis, cex.axis = opis, 
     main = "c                                                                                                       "
)


for(l in 1:6) {
  selection <- d_amplitude == l*0.01
  
  liczba <- numeric(60000)
  for(i in 1:60000) {
    liczba[i] <- (sum(termination_time < i & termination_time > 0 & selection))/sum(selection)
  }
  
  lines(t/1000, liczba, col = kolor[l+1], lwd = grubosc[l+1])
}

#amp_lev <- c("No oscillations", "Amplitude: 0.01", "0.02", "0.03", "0.04", "0.05", "0.06")
#legend(0, 0.55, lwd = c(2,2,2,2,2,2,2), col = kolor, amp_lev, cex = opis, bty = "n")


amp_lev <- c("No oscillations", "Amplitude: 0.01", "0.02", "0.03", "0.04", "0.05", "0.06")
legend(0, 1.02, lwd = grubosc, col = kolor, amp_lev, cex = opis, bty = "n")

#-----------------
# Estimates of Relaxation Time

relax_time <- function(t, tau) {
  exp(-t/tau)
}

t <- 1:60000
tau_value <- rep(NA, 11)
tau_liczba <- numeric(60000)

for(h in 0:7) {
  selection <- d_amplitude == h/100
  h_amplitude <- d_amplitude[selection]
  h_termination <- d_bound_time[selection]
  
  for(i in 1:60000) {
    tau_liczba[i] <- (sum(selection)-sum(h_termination < i & h_termination > 0))/sum(selection)
  }
  fit <- nls(tau_liczba ~ relax_time(t/1000, tau), start = list(tau = 10))
  if(fit[["convInfo"]][["isConv"]]) {
    k <- as.numeric(coef(fit))
    tau_value[h+1] <- k[1]
  } 
}

#----------
# dane

tau_value
tau_value/60
60*(tau_value/60 - round(tau_value/60))
tau_value[8] - 141*60

#------------

n_boots <- 1000

tau_matrix <- matrix(NA, nrow = n_boots, ncol = 8)

set.seed(1234)

for(b in 1:n_boots) {
  index <- sample(1:500, 500, replace=TRUE)
  
  for(h in 0:7) {
    selection <- (d_amplitude == h/100)
    h_amplitude <- d_amplitude[selection]
    h_termination <- d_bound_time[selection]
    b_amplitude <- h_amplitude[index]
    b_termination <- h_termination[index]
    
    for(i in 1:60000) {
      tau_liczba[i] <- (sum(selection)-sum(b_termination < i & b_termination > 0))/sum(selection)
    }
    if(tau_liczba[60000] < 1) {
      fit <- nls(tau_liczba ~ relax_time(t/1000, tau), start = list(tau = 10))
      if(fit[["convInfo"]][["isConv"]]) {
        k <- as.numeric(coef(fit))
        tau_matrix[b, h+1] <- k[1]
      }    
    }
  
  }
}


#write.csv2(tau_matrix,'Tau_Matrix.csv')

maciez <- read.csv2("~/Marcin/Studia/NeuroNetwork Model Alpha/Escape Time from Resting State/Tau_Matrix.csv")
tau_matrix <- as.matrix(maciez)
tau_matrix <- tau_matrix[ , 2:9]

tau_matrix

tau_up <- rep(NA, 11)
tau_down <- rep(NA, 11)

for(h in 0:7) {
  tau_up[h+1] <- quantile(tau_matrix[ , h+1], probs = 0.975, na.rm = TRUE)
  tau_down[h+1] <- quantile(tau_matrix[ , h+1], probs = 0.025, na.rm = TRUE)
  
}

tau_up
tau_down


plot(amplitude_l, tau_value/60, type = "p", cex = opis, pch = 16, log = "y",
     xlab = "Amplitude of Alpha Oscillations (8-12 Hz)", ylab = "Escape Latency (min)", 
     cex.lab = opis, cex.axis = opis, ylim = c(1,50000),
     main = "d                                                                                                       "
     )

escape_time <- tau_value/60

#---------------------------------------
# Extrapolation


liczba <- numeric(60000*11)
alpha_power <- numeric(60000*11)
alpha_amp <- numeric(60000*11)
t <- rep(1:60000, 11)/60000

for(h in 0:10) {
  selection <- (d_amplitude == h/100)

  for(i in 1:60000) {
    liczba[h*60000+i] <- (sum(selection)-sum(termination_time < i & termination_time > 0 & selection))/sum(selection)
    alpha_power[h*60000+i] <- (h/100)^2
    alpha_amp[h*60000+i] <- (h/100)
  }
  
}

#liczba[60000]*sum(selection)

fit <- nls(liczba ~ relax_time(t, exp(A*alpha_power + B*alpha_amp + C)), start = list(A = 0, B = 0, C = 0))
summary(fit)
k <- as.numeric(coef(fit))
AA <- k[1]
BB <- k[2]
CC <- k[3]



#-----------------
# Bootstrap

n_boots <- 100
counting <- 0
A_vector <- numeric(n_boots)
B_vector <- numeric(n_boots)
C_vector <- numeric(n_boots)
t <- 10*rep(1:6000, 11)/60000
liczba <- numeric(6000*11)
alpha_power <- numeric(6000*11)
alpha_amp <- numeric(6000*11)

prob_t <- numeric(11)
escape_t <- numeric(11)
extra_max <- 0
extra_min <- 1000000

set.seed(1234)

for(b in 1:n_boots) {
  index <- sample(1:500, 500, replace=TRUE)

  for(h in 0:10) {
    selection <- (d_amplitude == h/100)
    h_amplitude <- d_amplitude[selection]
    h_termination <- termination_time[selection]
    b_amplitude <- h_amplitude[index]
    b_termination <- h_termination[index]
    
    for(i in 1:6000) {
      liczba[h*6000+i] <- (sum(selection)-sum(b_termination < 10*i & b_termination > 0))/sum(selection)
      alpha_power[h*6000+i] <- (h/100)^2
      alpha_amp[h*6000+i] <- (h/100)
    }
  }
  fit <- nls(liczba ~ relax_time(t, exp(A*alpha_power + B*alpha_amp + C)), start = list(A = AA, B = BB, C = CC))
  if(fit[["convInfo"]][["isConv"]]) {
    k <- as.numeric(coef(fit))
    
    A_vector[b] <- k[1]
    B_vector[b] <- k[2]
    C_vector[b] <- k[3]  
  } else {
    counting <- counting + 1
    A_vector[b] <- AA
    B_vector[b] <- BB
    C_vector[b] <- CC
  }
}

counting
A_vector
B_vector
C_vector

max_value <- numeric(11)
min_value <- rep(NA, 11)

for(b in 1:n_boots) {
  for(h in 0:10) {
    escape_t[h+1] <- exp(A_vector[b]*(h/100)^2 + B_vector[b]*(h/100) + C_vector[b])
    max_value[h+1] <- max(max_value[h+1], escape_t[h+1])
    min_value[h+1] <- min(min_value[h+1], escape_t[h+1], na.rm = TRUE)
  }
  lines(amplitude_l, escape_t, col = "light grey")
  extra_max <- max(extra_max, escape_t[11])
  extra_min <- min(extra_min, escape_t[11])
}

for(a in 0:10) {
  lines(c(a/100, a/100), c(tau_down[a+1]/60, tau_up[a+1]/60))
}

points(amplitude_l, tau_up/60, pch = 45, cex = opis)
points(amplitude_l, tau_down/60, pch = 45, cex = opis)

points(amplitude_l, escape_time, type = "p", cex = opis, pch = 16)

for(h in 0:10) {
  prob_t[h+1] <- relax_time(10, exp(AA*(h/100)^2 + BB*(h/100) + CC))
  escape_t[h+1] <- exp(AA*(h/100)^2 + BB*(h/100) + CC)
}
lines(amplitude_l, escape_t, lwd = 1.5)


#tekst <- "Relaxation Time"
legenda <- c("Estimation (95% CI)", "Extrapolation", "Bootstrap (n = 100)")
#legend(-0.005, 60000, tekst, cex = opis, bty = "n")
legend(0, 60000, legenda, pch = c(16, NaN, NaN), lwd = c(NaN, 1.5, 1), col = c(1, 1, "dark grey"), cex = opis, bty = "n")


#----------------------

round(escape_t,2)
round(escape_t,2)/60
round(escape_t,2)[9] - 6*50

9*24
round(escape_t,2)[11]/60 - 9*24

prob_t[10]

max_value/60
min_value/60

max_value[11]/60/24
min_value[11]/60 - 2*24

escape_t[11]/60/24
(escape_t[11]/60/24 - 9)*24

extra_max
extra_min
