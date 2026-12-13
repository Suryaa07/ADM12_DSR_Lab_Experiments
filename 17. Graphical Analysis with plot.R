
co2 <- data.frame(CO2)
fit <- lm(uptake ~ log(conc) + Type * Treatment, data = co2)
plants <- levels(co2$Plant)
pal <- c(Qn="blue", Qc="skyblue", Mn="red", Mc="orange")
draw_curve <- function() {
  par(mar=c(4,4,3,2), las=1)
  plot(NA, xlim=c(0,1100), ylim=c(0,50), xlab="CO2", ylab="Uptake")
  for(p in plants) {
    d <- co2[co2$Plant==p,]
    lines(d$conc,d$uptake,type="b",col=pal[substr(p,1,2)],
          lty=ifelse(grepl("c",substr(p,2,2)),2,1),pch=16,lwd=2)
  }
  axis(1); abline(v=350,lty=3); text(350,3,"Ambient CO2")
  mtext("CO2 response curves",side=3)
  legend("topleft",plants,col=pal[substr(plants,1,2)],lty=1:2,pch=16)
}
six <- function() {
  plot(co2$uptake); plot(co2$Type); plot(uptake~Treatment,data=co2)
  plot(co2[,c("conc","uptake")]); plot(density(co2$uptake)); plot(fit,which=1)
}
par(mfrow=c(2,3)); six(); par(mfrow=c(1,1))
report <- function() {
  layout(matrix(c(1,1,2,1,1,3,4,5,6),3,3,byrow=TRUE))
  draw_curve(); boxplot(uptake~Treatment+Type,data=co2)
  barplot(tapply(co2$uptake,co2$Treatment,mean))
  matplot(1:4,matrix(1:8,4),type="b")
  plot(fitted(fit),resid(fit)); abline(h=0)
  hist(co2$uptake); layout(1)
}
report()
png("co2.png",width=1800,height=1200,res=300); report(); dev.off()
pdf("co2.pdf"); report(); dev.off()
svg("co2.svg"); report(); dev.off()
