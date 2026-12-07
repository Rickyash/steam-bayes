# R/bayes.R - model code.

# ---- 1. Empirical Bayes: fit the prior from the data -----------------------
fit_prior <- function(k, n) {
  neg_loglik <- function(par) {
    a <- exp(par[1]); b <- exp(par[2])       
    -sum(lbeta(a + k, b + n - k) - lbeta(a, b))
  }
  fit <- optim(c(log(2), log(1)), neg_loglik) 
  c(a = exp(fit$par[1]), b = exp(fit$par[2]))
}


# ---- 2. Conjugate update: prior + data = posterior ------------------------
posterior <- function(k, n, a, b) {
  a1 <- a + k
  b1 <- b + n - k
  data.frame(
    post_mean = a1 / (a1 + b1),    
    lo = qbeta(0.05, a1, b1),     
    hi = qbeta(0.95, a1, b1)        
  )
}


# ---- 3. Review-by-review replay ---------------------------------------------
replay_reviews <- function(k, n, a, b, max_steps = 300) {
  set.seed(1)
  m <- min(n, max_steps)
  rate <- k / n
  y <- rbinom(m, 1, rate)              
  pos  <- c(0, cumsum(y))              
  seen <- 0:m                          
  a_t <- a + pos                    
  b_t <- b + seen - pos
  data.frame(
    t = seen, a = a_t, b = b_t,
    mean = a_t / (a_t + b_t),
    lo = qbeta(0.05, a_t, b_t),
    hi = qbeta(0.95, a_t, b_t),
    raw = ifelse(seen == 0, NA, pos / pmax(seen, 1))   
  )
}


# ---- 4. Recommender simulation (multi-armed bandit) -----------------------
run_bandit <- function(p, rounds, strategy, seed) {
  set.seed(seed)
  K <- length(p)
  a <- rep(1, K); b <- rep(1, K)
  choice <- integer(rounds)
  A <- B <- matrix(0, rounds, K)       
  pick_max <- function(x) {            
    best <- which(x == max(x))
    best[sample.int(length(best), 1)]
  }
  for (t in 1:rounds) {
    arm <- switch(strategy,
      ts     = pick_max(rbeta(K, a, b)),
      greedy = pick_max(a / (a + b)),
      random = sample.int(K, 1))
    liked <- runif(1) < p[arm]         
    a[arm] <- a[arm] + liked
    b[arm] <- b[arm] + !liked
    choice[t] <- arm
    A[t, ] <- a; B[t, ] <- b
  }
  list(choice = choice, A = A, B = B,
       regret = cumsum(max(p) - p[choice]))
}
