#' Optimal number of airline tickets to sell
#'
#' Calculates how many tickets to sell for a flight with N seats so that
#' the probability of the plane being overbooked equals \code{gamma}. The answer
#' is found using the binomial distribution and using the
#' normal approximation to the binomial. Two plots are drawn, one for each method.
#'
#' @param N Number of seats on the flight.
#' @param gamma Probability that the plane is overbooked.
#' @param p Probability that someone shows up for the flight.
#'
#' @return A named list containing-
#' \describe{
#'   \item{nd}{Number of tickets to sell, using the binomial distribution.}
#'   \item{nc}{Number of tickets to sell, using the normal approximation.}
#'   \item{N}{Number of seats on the flight.}
#'   \item{p}{Probability of a show.}
#'   \item{gamma}{Probability of overbooking.}
#' }
#'
#' @importFrom stats pbinom pnorm optimize
#' @importFrom graphics plot abline curve
#'
#' @export
ntickets = function(N, gamma, p){

  # Discrete
  n = seq(N, floor(N + N/10), by = 1)
  obj_d = 1 - gamma - pbinom(N, n, p)
  nd = max(n[obj_d <= 0])

  # Continuous
  f_c = function(x){
    1 - gamma - pnorm(N, mean = x*p, sd = sqrt(x*p*(1-p)))
  }
  op = optimize(function(x) abs(f_c(x)), interval = c(N, N + N/10))
  nc = op$minimum

  # Discrete Plot
  plot(n, obj_d,
       type = "b",
       pch = 21,
       bg = "Blue",
       xlab = "n",
       ylab = "Objective",
       main = paste0("Objective Vs n to find optimal tickets sold\n(", nd, ") gamma=", gamma, " N=", N, " discrete"))
  abline(h = 0, v = nd, col = "Red", lwd = 2)

  # Continuous Plot
  curve(f_c, from = N, to = N + N/10,
        lwd = 2,
        xlab = "n",
        ylab = "Objective",
        main = paste0("Objective Vs n to find optimal tickets sold\n(", round(nc, 4), ") gamma=", gamma, " N=", N, " continuous"))
  abline(h = 0, v = nc, col = "Blue", lwd = 2)

  # Named list
  result = list(nd = nd, nc = nc, N = N, p = p, gamma = gamma)
  print(result)
  invisible(result)
}
