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
  
  
  plot(x, y3, ylim = c(0,100), xlim = c(0,1000), type = "l",  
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

model_runs <- 1000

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

amplitude <- 0.07
phase_v <- runif(model_runs, min = 0, max = 2*3.14)
alpha_freq_v <- exp(runif(model_runs, min = 1, max = 3))  #logarithm scale

max(alpha_freq_v)
min(alpha_freq_v)

timestamp()

for(i in 1:model_runs) {

    phase <- phase_v[i]
    alpha_freq <- alpha_freq_v[i]
    period <- (1000/alpha_freq)/(2*3.14)
    
    network_connections <- Network_definition()
    state <- Network_init()
    s <- state[ ,1]
    t <- state[, 2]
    
    simulation <- Network_evolution_noinput()

    decision <- Which_wins_when(set_bound)

    dane[i, ] <- c(N_size, n_groups, n_size, n_density, n_to_N_density, N_density, 
                   inhibition_level, r_default, r_active, number_of_iterations, max_time, 
                   amplitude, phase, alpha_freq, period, set_bound, decision)
    
    if(i == 1 | i == 200 | i == 300 | i == 400 | i == 500 | i == 600 | i == 700 | i == 800 | i == 900) {
      print(i)
      timestamp()
    }

}


write.csv2(dane,'Escape_Time_07.csv')
timestamp()

View(dane)
getwd() 

#-----------------------------------------------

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
# s <- 0.05
s <- 0.1
x <- 15

Moving_Average(x, s, t)
smoothing_kernel <- exp(-(1/s)^2*(log(x/alpha_freq))^2)
plot(alpha_freq, smoothing_kernel)

sum(smoothing_kernel > 0.2)

max(alpha_freq[which_wins == -1])

#-------------
# Wykres

opis <- 1.2

Moving_Average <- function(x, s, t) {
  smoothing_kernel <- exp(-(1/s)^2*(log(x/alpha_freq))^2)
  value_at_x <- sum(smoothing_kernel*(which_wins == 0 | bound_time > t))
  normalization_at_x <- sum(smoothing_kernel)
  return(value_at_x/normalization_at_x)
}


t <- 60000
s <- 0.1

freq_points <- 110:350/100
freq_vector <- exp(freq_points)
stable_at_freq <- numeric(241)

for(f in 110:350) {
  stable_at_freq[f - 109] <- Moving_Average(exp(f/100), s, t)
  
}

plot(freq_vector, 1-stable_at_freq, type ="l", log = "x", cex.lab = opis, cex.axis = opis, ylim = c(0,1), xlim = c(2.5,40), 
     xlab = "Frequency of Oscillations (3-30 Hz)", ylab = "Escape Probability", lwd = 2, col = "dark blue")
abline(v = 8, lty = 2)
abline(v = 12, lty = 2)

exp(3)
exp(1)

exp(1.5)
exp(3.5)

#legend(12, 0.4, "Escape Prob.", cex = opis, bty = "n")
#line_names <- c("0.07")
#legend(14, 0.3, lwd = c(2,2), col = c("dark blue", "violet", 6), line_names, cex = opis, bty = "n")

#---------------------
