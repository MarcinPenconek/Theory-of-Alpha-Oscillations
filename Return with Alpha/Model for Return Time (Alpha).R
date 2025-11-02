#-------------------------------------------------------------#
#                  Neural Network Decison Model               #
#                        Marcin Penconek                      #
#-------------------------------------------------------------#


# Model for Return Time with Alpha Waves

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

#------------------
# Stimulus

Stimulus_definition_t_random = function(duration, input_A, input_B) {
  
  stimulus <- matrix(0, nrow = duration, ncol = size)
  
  connect_A <- rep(1, len = to_A)
  connect_B <- rep(1, len = to_B)
  
  r_A <- rpois(duration, lambda = input_A)
  r_B <- rpois(duration, lambda = input_B)
  
  for(k in 1:duration) {
    stimulus[k, ] <- c(connect_A*r_A[k], numeric(n_size - to_A), 
                       connect_B*r_B[k], numeric(n_size - to_B), numeric(size - 2*n_size))
  }
  return(stimulus)
}




#----------------------------------------
# Network evolution function

Network_evolution_input = function() {
  
  AB_max <- 100
  min_level <- 15
  current_time <- 0
  
  current_stimulus <- numeric(size)
  stimulus_finished <- 0
  
  active_groups <- numeric(n_groups + 1)

  s <- state[ ,1]
  t <- state[ ,2]
  k <- 1
  j <- 0

  time_vector <- rexp(number_of_iterations, rate = r_default)
  simulation <- matrix(0, nrow = number_of_iterations, ncol = (2 + n_groups + 1 + 4))

  while(j < number_of_iterations & AB_max > min_level & current_time < max_time) {
    
    j <- j + 1
    
    if(current_time > event_starts & current_time < event_ends) {
      current_stimulus <- stimulus[k,]
      k <- round((current_time - event_starts)/fixed_for) + 1
    }
    
    if(stimulus_finished == 0 & current_time > event_ends) {
      current_stimulus <- numeric(size)
      stimulus_finished <- 1
    }
    
 
    current_time <- min(t)
    current_inhibition <- inhibition_level + amplitude*sin(current_time/period + phase)
    
    for(i in 1:size) if(t[i] == current_time) { Min_i <- i }

    for(i in 1:(n_groups + 1)) {
      active_groups[i] <- sum(s*groups[ ,i + 1])
    }
    
    simulation[j, ] <- c(j, current_time, active_groups, Min_i, 0, 0, 0)
    if(current_time > event_ends) { AB_max <- max(active_groups[1], active_groups[2]) }
    
    active <- sum(s)    
    cutoff <- (active/size)^2/current_inhibition
    
    active_connections <- sum(s*network_connections[Min_i, ])
    all_connections <- sum(network_connections[Min_i, ])
    
    change_factor <- (current_stimulus[Min_i] + active_connections)/(current_stimulus[Min_i] + all_connections)
    
    if(change_factor > cutoff) {
      s[Min_i] <- 1
      t[Min_i] <- current_time + 1/r_active
    } else {
      s[Min_i] <- 0
      t[Min_i] <- current_time + time_vector[j]
    }
    simulation[j, 7] <- s[Min_i]*(Min_i <= 100)
    simulation[j, 8] <- s[Min_i]*((Min_i > 100) & (Min_i <= 200))
    simulation[j, 9] <- s[Min_i]*(Min_i > 200)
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
  
  A_count <- sum(simulation[beg_index:end_index, 7])
  B_count <- sum(simulation[beg_index:end_index, 8])
  time_bin <- (simulation[end_index, 2] - simulation[beg_index, 2])/1000
  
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
    bound_time <- simulation[b, 2]
    pool_A <- freq[1]
    pool_B <- freq[2]
    which_wins <- sign(freq[1] - freq[2])
  }
  
  return(c(bound_level, bound_time, pool_A, pool_B, which_wins))
}


Returns_when <- function(bound, start_time) {
  
  bound_level <- 0
  bound_time <- 0
  pool_A <- 0
  pool_B <- 0
  
  b <- min(simulation[, 1][simulation[, 2] > start_time])
  if(b < length(simulation[, 1])) { 
    freq <- Freq_Analysis(b - updates_per_30ms, b)
  } else { freq <- c(0,0,0) }
  
  while(max(freq[1], freq[2]) > bound & b + freq_step < length(simulation[, 1])) {
    b <- b + freq_step
    freq <- Freq_Analysis(b - updates_per_30ms, b)
  }
  
  if(b + freq_step + 1 < length(simulation[, 1])) { 
    bound_level <- max(freq[1], freq[2])
    bound_time <- simulation[b, 2]
    pool_A <- freq[1]
    pool_B <- freq[2]

  }
  
  return(c(bound_level, bound_time, pool_A, pool_B))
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

to_A <- 50
to_B <- 50
fixed_for <- 30

n_A <- 10
n_B <- 0

event_starts <- 0
event_ends <- 1000

duration <- round((event_ends - event_starts)/fixed_for + 1)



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

dec_bound <- 50
ret_bound <- 20

runs_per_amplitude <- 500

dec_level <- 0
dec_time <- 0
dec_pool_A <- 0
dec_pool_B <- 0
which_wins <- 0

return_level <- 0
return_time <- 0
ret_pool_A <- 0
ret_pool_B <- 0

dane <- data.frame(N_size, n_groups, n_size, n_density, n_to_N_density, N_density, 
                   inhibition_level, r_default, r_active, number_of_iterations, max_time, 
                   amplitude, phase, alpha_freq, period, 
                   event_starts, event_ends, n_A, n_B, 
                   dec_bound, dec_level, dec_time, dec_pool_A, dec_pool_B, which_wins, 
                   ret_bound, return_level, return_time, ret_pool_A, ret_pool_B)

groups <- Grouping_variable()


for(l in 0:10) {
  
  timestamp()
  amplitude <- 0.01*l
  phase_v <- runif(runs_per_amplitude, min = 0, max = 2*3.14)
  alpha_freq_v <- runif(runs_per_amplitude, min = 8, max = 12)
  
  for(i in 1:runs_per_amplitude) {

    phase <- phase_v[i]
    alpha_freq <- alpha_freq_v[i]
    period <- (1000/alpha_freq)/(2*3.14)
    
    stimulus <- Stimulus_definition_t_random(duration, n_A, n_B)
    
    network_connections <- Network_definition()
    state <- Network_init()
    s <- state[ ,1]
    t <- state[, 2]
    
    simulation <- Network_evolution_input()

    decision <- Which_wins_when(dec_bound)
    if(decision[5] != 0) { return_back <- Returns_when(ret_bound, event_ends) } else { return_back <- c(0,0,0,0)}

    dane[i + l*runs_per_amplitude, ] <- c(N_size, n_groups, n_size, n_density, n_to_N_density, N_density, 
                   inhibition_level, r_default, r_active, number_of_iterations, max_time, 
                   amplitude, phase, alpha_freq, period, 
                   event_starts, event_ends, n_A, n_B,
                   dec_bound, decision, ret_bound, return_back)
    
    
    
  }

}


write.csv2(dane,'Return_Time_w_Alpha.csv')

View(dane)
getwd() 


#-----------------------------

dane <- read.csv2("~/Marcin/Studia/Dysertacja/Return with Alpha/Return_Time_w_Alpha.csv")

amplitude <- dane$amplitude
decisions <- dane$which_wins != 0
n_decisions <- numeric(11)
no_return <- numeric(11)
median_return_time <- numeric(10)
sd_ret_time <- numeric(10)

recoded_return_time <- dane$return_time
recoded_return_time[recoded_return_time == 0 & decisions] <- 60000
recoded_return_time <- recoded_return_time - 1000

for(a in 0:10) { 
  selection <- (amplitude == a/100) 
  n_decisions[a+1] <- sum(decisions & selection)
  no_return[a+1] <- sum(decisions & recoded_return_time == 59000 & selection)
  if(a < 10) { median_return_time[a+1] <- median(recoded_return_time[decisions & selection]) }
  }

n_decisions
no_return
median_return_time

#---------------
# Bootstrap

boot_ret_time <- matrix(NA, nrow = 1000, ncol = 10)
low_ret_time <- numeric(10)
high_ret_time <- numeric(10)

set.seed(1234)

for(a in 0:9) { 
  selection <- (amplitude == a/100) 
  data_size <- sum(decisions & selection)
  boot_recoded <- recoded_return_time[decisions & selection]
  
  for(i in 1:1000) {
    index <- sample(1:data_size, data_size, replace=TRUE)
    b_recoded <- boot_recoded[index]
    boot_ret_time[i, a+1] <- median(b_recoded)
  }
  
  low_ret_time[a+1] <- quantile(boot_ret_time[, a+1], probs = 0.025)
  high_ret_time[a+1] <- quantile(boot_ret_time[, a+1], probs = 0.975)
}

median_return_time
low_ret_time
high_ret_time

#-----------------

amp_for_dec <- amplitude[decisions]
ret_time_dec <- recoded_return_time[decisions]

opis <- 1.2
data_size <- length(ret_time_dec)
set.seed(123456)

plot(amp_for_dec + rnorm(data_size, mean = 0, sd = 0.002), ret_time_dec/1000, 
     type = "p", xlim = c(-0.005, 0.105), ylim = c(0, 15), pch = 16, cex = 0.5, 
     xlab = "Amplitude of Alpha Oscillations (8-12 Hz)", ylab = "Median Return Latency (s)", 
     col = "light grey", cex.lab = opis, cex.axis = opis, 
     main = "d                                                                                                       "
)

lines(0:9/100, median_return_time/1000, type = "l", col = "black", lty = 2)
points(0:9/100, median_return_time/1000, pch = 19, cex = opis, col = "black")

for(l in 0:9) {
  lines(c(0.01*l, 0.01*l), c(low_ret_time[l+1]/1000, high_ret_time[l+1]/1000), lwd = 1)
}
points(0:9/100, low_ret_time/1000, cex = 1.5, pch = 45, col = "black")
points(0:9/100, high_ret_time/1000, cex = 1.5, pch = 45, col = "black")

legend(0.04, 15, "Median (95% CI)", pch = 19, lwd = 1, lty = 2, cex = opis, bty = "n")


#plot(0:10/100, median_return_time/1000, type = "p", cex = 1.2, pch = 16, lwd = 1, xlim = c(0,0.1), ylim = c(0,10), 
#     xlab = "Amplitude of Alpha Oscillations", ylab = "Median Return Time (s)", cex.lab = opis, cex.axis = opis, 
#     main = "d                                                                                                       "
#)

