R_Net <- function (D,G) {
  N<-D-G
  return(N)
}

Div_1<-rep(1,100)
Div_2<-c(rep(1,50),seq(from=1.02,to=2,by=.02))
G_1<-1/Div_1
G_2<-1/Div_2

R_1<-R_Net(Div_1,G_1)
R_2<-R_Net(Div_2,G_2)

time1=seq(1,100,by=1)
Sp_Rich <- function (N_0,R,t) {
  y=N_0*(exp(t*R))
}

Rich1<-Sp_Rich(1000, R_1,time1)
Rich2<-Sp_Rich(1000, R_2,time1)

# Figure 1 scenario 1
par(mfrow = c(1, 1))
par(mar = c(5, 5, 2, 2))  # extra left margin so the larger y label isn't cut off
plot(x=time1,y=Rich1, xlab = "Time /generation", ylab = "ln(Divt / arbitrary units per generation)", log="y",main="RDiv is constant at 1 a.u.", cex.main = 2,
     type = "l", col = "blue", lwd = 3,
     cex.lab = 1.8,   # axis label size
     cex.axis = 1.5)  # tick number size

# Figure 1 scenario 2
par(mar = c(5, 5, 2, 2))  # extra left margin so the larger y label isn't cut off
plot(x=time1,y=Rich2, xlab = "Time /generation", ylab = "ln(Divt / arbitrary units per generation)", log="y",main="RDiv is constant at 1 a.u., then increases 0.02 a.u. per generation", cex.main = 2,
     type = "l", col = "blue",lwd = 3,
     cex.lab = 1.8,   # axis label size
     cex.axis = 1.5)  # tick number size


# Microevolutionary view
par(mar = c(5, 5, 2, 2))
y <- rep(c(0, 1), length.out = 21)
plot(y, type = "l", xaxt = "n", yaxt = "n", bty = "l", cex.lab = 1.8, main="Microevolutionary view", cex.main = 2, col = "blue",lwd = 3,
     xlab = "Time", ylab = "Divergence", ylim = c(-1, 2))

# Macroevolutionary view
y_flat <- rep(0.5, 21)
plot(y_flat, type = "l", xaxt = "n", yaxt = "n", bty = "l", cex.lab = 1.8, main="Macroevolutionary view", cex.main = 2, col = "blue",lwd = 3,
     xlab = "Time", ylab = "Divergence", ylim = c(-1, 2))
     