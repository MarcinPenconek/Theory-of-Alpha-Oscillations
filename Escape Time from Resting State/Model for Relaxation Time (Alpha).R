#-------------------------------------------------------------#
#                  Neural Network Decison Model               #
#                        Marcin Penconek                      #
#-------------------------------------------------------------#


# Model for Relaxation Time with Alpha Waves

# no input
# density: 0.55 i 0.36
# iterations: 500000

# fixed firing 
# 0.07
# 0.006



#----------------------------------------------
# SECTION 1: Functions
#----------------------------------------------

Grouping_variable = function() {
  
  size <- n_groups*n_size + N_size
  ggroups <- c(rep(1:n_groups, each = n_size, len = n_groups*n_size), rep(n_groups + 1, len = N_size))
  groups <- matrix(0, nrow = size, ncol = n_groups + 2)
  groups[ ,1] <- ggroups
  for(i in 1:size) {
    groups[i, ggroups[i] + 1] <- 1
  }
  return(groups)
}


#----------------------------------------------
# Defining network connections


Network_definition = function() {
  
  network_connections <- matrix(FALSE, nrow = size, ncol = size)
  u <- runif(size*size, min = 0, max = 1)
  
  for(i in 1:size) {
    for(j in 1:size) {
      if((groups[i, 1] == n_groups + 1) & (groups[j, 1] == n_groups + 1)) {
        if(u[size*(i-1) + j] < N_density) {
          network_connections[i, j] <- TRUE
        }
      } else if(groups[i, 1] == groups[j, 1]) {
        if(u[size*(i-1) + j] < n_density) {
          network_connections[i, j] <- TRUE
        }
      } else {
        if(u[size*(i-1) + j] < n_to_N_density) {
          network_connections[i, j] <- TRUE
        }
      }
    }
  }
  return(network_connections)
}


#----------------------------------------------
# Initiating the network with random inputs

Network_init = function() {
  
  prob_s <- runif(size, min = 0, max = 1)
  t <- rexp(size, rate = r_default)
  s <- logical(size)
  
  for(i in 1:size) {
    if(prob_s[i] < inhibition_level) {
      s[i] <- TRUE
      t[i] <- rexp(1, rate = r_active)
    }
    else {
      s[i] <- FALSE
    }
  }
  state <- matrix(0, nrow = size, ncol = 2)
  state[ ,1] <- s
  state[ ,2] <- t
  
  return(state)
}




#----------------------------------------
# Network evolution function

Network_evolution_noinput = function() {
  
  AB_max <- 0
  max_level <- 80
  current_time <- 0
  active_groups <- numeric(n_groups + 1)

  s <- state[ ,1]
  t <- state[ ,2]
  j <- 0

  time_vector <- rexp(number_of_iterations, rate = r_default)
  simulation <- matrix(0, nrow = number_of_iterations, ncol = (1 + n_groups + 1 + 4))

  while(j < number_of_iterations & AB_max < max_level & current_time < max_time) {
    
    j <- j + 1
 
    current_time <- min(t)
    current_inhibition <- inhibition_level + amplitude*sin(current_time/period + phase)
    
    for(i in 1:size) if(t[i] == current_time) { Min_i <- i }

    for(i in 1:(n_groups + 1)) {
      active_groups[i] <- sum(s*groups[ ,i + 1])
    }
    
    simulation[j, ] <- c(current_time, active_groups, Min_i, 0, 0, 0)
    AB_max <- max(active_groups[1], active_groups[2])
    
    active <- sum(s)    
    cutoff <- (active/size)^2/current_inhibition
    
    active_connections <- sum(s*network_connections[Min_i, ])
    all_connections <- sum(network_connections[Min_i, ])
    
    change_factor <- (active_connections)/all_connections
    
    if(change_factor > cutoff) {
      s[Min_i] <- 1
      t[Min_i] <- current_time + 1/r_active
    } else {
      s[Min_i] <- 0
      t[Min_i] <- current_time + time_vector[j]
    }
    simulation[j, 6] <- s[Min_i]*(Min_i <= 100)
    simulation[j, 7] <- s[Min_i]*((Min_i > 100) & (Min_i <= 200))
    simulation[j, 8] <- s[Min_i]*(Min_i > 200)
  }
  simulation <- subset(simulation, simulation[ ,1] != 0)
  return(simulation)
}


#----------------------------------------------
# Visualization
  
Activation_plot <- function(x, y1, y2, y3, decision) {
  
  #  if(decision[1] == 1) {
  #    decision_text <- c("A won: ", decision[2])
  #  } else if(decision[1] == -1) {
  #    decision_text <- c("B won: ", decision[2])
  #  } else {
  #    decision_text <- c("", "")
  #  }
  
  if(decision[1] == 0) {
    dectext <- "" 
  } else { 
    dectext <- round(decision[2], 0)
  }
  
  
  plot(x, y3, ylim = c(0,100), xlim = c(0,70000), type = "l",  
       #xlab = "Time (ms)", ylab = "% active", 
       xlab = "", ylab = "", 
       main = "a                                                                                                                                     ", 
       cex.main = 1.5, cex.axis = 1.2)
  lines(x, y1, type = "l", col = "red", lwd=1.5)
  lines(x, y2, type = "l", col = "blue", lwd=1.5)

}



Freq_Analysis <- function(beg_index, end_index) {
  
  A_count <- sum(simulation[beg_index:end_index, 6])
  B_count <- sum(simulation[beg_index:end_index, 7])
  time_bin <- (simulation[end_index, 1] - simulation[beg_index, 1])/1000
  
  return(c((A_count/100)/time_bin, (B_count/100)/time_bin, time_bin))
}



Which_wins_when <- function(bound) {
  
  bound_level <- 0
  bound_time <- 0
  pool_A <- 0
  pool_B <- 0
  which_wins <- 0
  
  b <- updates_per_30ms + 1
  if(b < length(simulation[, 1])) { 
    freq <- Freq_Analysis(b - updates_per_30ms, b)
  } else { freq <- c(0,0,0) }
  
  while(max(freq[1], freq[2]) < bound & b + freq_step < length(simulation[, 1])) {
    b <- b + freq_step
    freq <- Freq_Analysis(b - updates_per_30ms, b)
  }
  
  if(b + freq_step + 1 < length(simulation[, 1])) { 
    bound_level <- max(freq[1], freq[2])
    bound_time <- simulation[b, 1]
    pool_A <- freq[1]
    pool_B <- freq[2]
    which_wins <- sign(freq[1] - freq[2])
  }
  
  return(c(bound_level, bound_time, pool_A, pool_B, which_wins))
}



#----------------------------------------------
# SECTION 2.PARAMETERS
#----------------------------------------------

# Network Parameters

N_size <- 800
n_groups <- 2
n_size <- 100
size <- n_groups*n_size + N_size

n_density <- 0.55
n_to_N_density <- 0.36
N_density <- 0.36


#----------------------------------------------
# Global parameters

inhibition_level <- 0.13
r_default <- 0.006
r_active <- 0.07

#----------------------------------------------
# Alpha waves

phase <- 0
amplitude <- 0.05
alpha_freq <- 10
period <- (1000/alpha_freq)/(2*3.14)

#----------------------------------------------
# Simulation parameters

number_of_iterations <- 1000000
max_time <- 60000

set_bound <- 50

#-----------------------------------
# Parameters for Frequency Analysis

updates_per_30ms <- 480
freq_step <- 160


#------------------------------------------------
# SECTION 3: Running the model
#------------------------------------------------


#for(i in 1:1) {
  
#  groups <- Grouping_variable()
#  network_connections <- Network_definition()
#  state <- Network_init()
#  s <- state[ ,1]
#  t <- state[, 2]
  
#  simulation <- Network_evolution_noinput()

#  Activation_plot(simulation[ ,1], simulation[ ,2], simulation[ ,3], simulation[ ,4]*(100/N_size), c(0,0))

#}



#------------------------------------------------
# SECTION 4: Generating a sample of simulations
#------------------------------------------------

runs_per_condition <- 100

bound_level <- 0
bound_time <- 0
pool_A <- 0
pool_B <- 0
which_wins <- 0

dane <- data.frame(N_size, n_groups, n_size, n_density, n_to_N_density, N_density, 
          inhibition_level, r_default, r_active, number_of_iterations, max_time, 
          amplitude, phase, alpha_freq, period, set_bound, 
          bound_level, bound_time, pool_A, pool_B, which_wins)

groups <- Grouping_variable()


for(l in 0:10) {
  
  timestamp()
  amplitude <- 0.01*l
  phase_v <- runif(runs_per_condition, min = 0, max = 2*3.14)
  alpha_freq_v <- runif(runs_per_condition, min = 8, max = 12)
  
  for(i in 1:runs_per_condition) {

    phase <- phase_v[i]
    alpha_freq <- alpha_freq_v[i]
    period <- (1000/alpha_freq)/(2*3.14)
    
    network_connections <- Network_definition()
    state <- Network_init()
    s <- state[ ,1]
    t <- state[, 2]
    
    simulation <- Network_evolution_noinput()

    decision <- Which_wins_when(set_bound)

    dane[i + l*runs_per_condition, ] <- c(N_size, n_groups, n_size, n_density, n_to_N_density, N_density, 
                   inhibition_level, r_default, r_active, number_of_iterations, max_time, 
                   amplitude, phase, alpha_freq, period, set_bound, decision)
    
  }

}


write.csv2(dane,'Escape_Time_w_Alpha_5.csv')

View(dane)
getwd() 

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
     main = "a                                                                                                       "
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

#---------------------

ile <- sum(d_bound_time == 0)
ile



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
     main = "b                                                                                                       "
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
# juz dziala


selection <- d_amplitude == 0.07

t <- 1:60000

for(i in 1:60000) {
  liczba[i] <- (sum(selection)-sum(termination_time < i & termination_time > 0 & selection))/sum(selection)
}

liczba[60000]*sum(selection)

fit <- nls(liczba ~ relax_time(t/1000, tau), start = list(tau = 10))
summary(fit)

#no oscillations: 54s/55
#0.01: 59s/56/55
#0.02: 64s/63/62
#0.03: 112s/110/108
#0.04: 182s/173/168
#0.05: 364s/351/384
#0.06: 5608s/3148/2597 = 93m/52m/43
#0.07: 7097s/9470/8512 = 118m/157m/142m = 2h/2h37/2h22m

escape_time <- c(55/60, 55/60, 62/60, 108/60, 168/60, 384/60, 2597/60, 8512/60, NA, NA, NA)
plot(amplitude_l, escape_time, type = "p", cex = 1.2, pch = 16, log = "y",
     xlab = "Amplitude of Alpha Oscillations (8-12 Hz)", ylab = "Relaxation Time (min)", 
     cex.lab = opis, cex.axis = opis, ylim = c(1,49000))


#---------------------------------------
# Relationship - dziala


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

liczba[60000]*sum(selection)

relax_time <- function(t, tau) {
  exp(-t/tau)
}

fit <- nls(liczba ~ relax_time(t, exp(A*alpha_power + B*alpha_amp + C)), start = list(A = 0, B = 0, C = 0))
summary(fit)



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

for(h in 0:10) {
  selection <- (d_amplitude == h/100)
  
  for(i in 1:6000) {
    liczba[h*6000+i] <- (sum(selection)-sum(termination_time < 10*i & termination_time > 0 & selection))/sum(selection)
    alpha_power[h*6000+i] <- (h/100)^2
    alpha_amp[h*6000+i] <- (h/100)
  }
}
fit <- nls(liczba ~ relax_time(t, exp(A*alpha_power + B*alpha_amp + C)), start = list(A = AA, B = BB, C = CC))
k <- as.numeric(coef(fit))
AA <- k[1]
BB <- k[2]
CC <- k[3]

for(h in 0:10) {
  escape_t[h+1] <- exp(AA*(h/100)^2 + BB*(h/100) + CC)
}
lines(amplitude_l, escape_t)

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
  
}

points(amplitude_l, escape_time, type = "p", cex = opis, pch = 16)

AA <- 1101
BB <- -15
CC <- -0.07

prob_t <- numeric(11)
escape_t <- numeric(11)

for(h in 0:10) {
  prob_t[h+1] <- relax_time(10, exp(AA*(h/100)^2 + BB*(h/100) + CC))
  escape_t[h+1] <- exp(AA*(h/100)^2 + BB*(h/100) + CC)
}

round(escape_t,2)
prob_t[9]

lines(amplitude_l, escape_t)

max_value
min_value

max_value[11]/60/24
min_value[11]/60/24

escape_t[11]/60/24
(escape_t[11]/60/24 - 8)*24
