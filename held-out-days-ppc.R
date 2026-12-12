# Run from the project folder. No refitting is required.
model_file <- "ridership_fit_nonhierarchical_log1p_gpu_300.rds"
output <- "checks/held-out-days"
n_draws <- 400L

suppressPackageStartupMessages({
  library(brms)
  library(data.table)
  library(matrixStats)
})
source("data_processing.R")
fit <- readRDS(model_file)
training <- prepare_ridership_data(n_stations = 300L, seed = 2025L, log_rolling = TRUE)

# The pooled fit omits station IDs. Reconstruct the exact training rows first.
for (key in names(fit$data)) {
  x <- training$model_data[[key]]
  y <- fit$data[[key]]
  if (is.factor(x)) {
    stopifnot(identical(as.character(x), as.character(y)))
  } else stopifnot(isTRUE(all.equal(x, y, check.attributes = FALSE)))
}

# Only observed training stations on dates after fitting. Rebuild the test
# table using 2025 scaling, even if the saved CSV was edited.
cases <- prepare_test_2026(training)
dates <- sort(unique(cases$date))
day_index <- match(cases$date,dates)
day_sim <- matrix(0,nrow=n_draws,ncol=length(dates))
dir.create(output, recursive = TRUE, showWarnings = FALSE)
path <- function(name) file.path(output, name)
set.seed(20261212)
# Use the same posterior draws across batches so each row represents one replicate.
ids <- sample.int(posterior::ndraws(fit), n_draws)
shape <- as.numeric(posterior::as_draws_matrix(fit, variable = "shape")[ids, "shape"])
observed <- cases$ride_count
N <- nrow(cases)
forecast <- lower <- upper <- numeric(N)
totals <- squares <- numeric(n_draws)
# Frequencies give exact empirical quantiles without storing all simulated counts.
# Bin 1001 holds the overflow. Check that the 95th percentile lies below it.
bins <- 1002L
freq <- matrix(0, n_draws, bins)
breaks <- c(0,1,5,10,20,40,80,160,320,640,Inf)
groups <- findInterval(0:(bins-1L), breaks)
batch_size <- 5000L
for (start in seq.int(1L, N, by = batch_size)) {
  ix <- start:min(start + batch_size - 1L, N)
  mu <- posterior_epred(fit, newdata = cases[ix], draw_ids = ids)
  # Simulate actual negative binomial counts, including observation noise.
  # R fills each column with all posterior draws for one station-day.
  sim <- matrix(rnbinom(length(mu), size = shape, mu = as.vector(mu)), nrow = n_draws)
  stopifnot(all(is.finite(sim)))
  # Sum within each draw to preserve shared parameter uncertainty.
  j <- unique(day_index[ix])
  day_sim[,j] <- day_sim[,j,drop=FALSE] + t(rowsum(t(sim),day_index[ix],reorder=FALSE))
  forecast[ix] <- colMeans(mu)
  interval <- colQuantiles(sim, probs = c(0.025, 0.975), type = 1, drop = FALSE)
  lower[ix] <- interval[,1]
  upper[ix] <- interval[,2]
  totals <- totals + rowSums(sim)
  squares <- squares + rowSums(sim^2)
  code <- pmin(sim, bins - 1L) * n_draws + seq_len(n_draws)
  freq <- freq + matrix(tabulate(code, n_draws * bins), nrow = n_draws)
}
stopifnot(all(rowSums(freq) == N))
q95 <- apply(freq, 1, function(f) which(cumsum(f) >= 0.95*N)[1] - 1L)
stopifnot(all(q95 < bins - 1L))
replicated <- data.table(mean = totals/N, sd = sqrt((squares - totals^2/N)/(N-1)),
                         zero_pct = 100*freq[,1]/N, p95 = q95)
actual <- c(mean(observed), sd(observed), 100*mean(observed == 0),
            quantile(observed, .95, type=1, names=FALSE))
ppc <- data.table(statistic = names(replicated), observed = actual,
                  simulated_median = sapply(replicated, median),
                  low = sapply(replicated, quantile, .025, names=FALSE),
                  high = sapply(replicated, quantile, .975, names=FALSE))
daily <- cases[, .(station = as.character(station), date, observed = ride_count,
                    baseline = rolling_4wk)]
daily[, `:=`(predicted = forecast, lo95 = lower, hi95 = upper)]
stopifnot(all(rowSums(day_sim)==totals))
by_day <- daily[,.(stations=.N,actual=sum(observed),predicted=sum(predicted),
                    baseline=sum(baseline)),by=date]
stopifnot(identical(by_day$date,dates))
by_day[, `:=`(lo95=colQuantiles(day_sim,probs=.025,type=1),
               hi95=colQuantiles(day_sim,probs=.975,type=1))]
by_day[, covered:=actual>=lo95 & actual<=hi95]
fwrite(by_day,path("days.csv"))
monthly <- daily[,.(days=uniqueN(date),stations=uniqueN(station),station_days=.N,
                    observed_mean=mean(observed),predicted_mean=mean(predicted),
                    mae=mean(abs(predicted-observed)),baseline_mae=mean(abs(baseline-observed)),
                    coverage=mean(observed>=lo95 & observed<=hi95)),by=.(month=format(date,"%Y-%m"))]
fwrite(monthly,path("months.csv"))
by_station <- daily[, .(days=.N, actual=mean(observed), predicted=mean(predicted),
                        mae=mean(abs(predicted-observed)), baseline_mae=mean(abs(baseline-observed)),
                        coverage=mean(observed >= lo95 & observed <= hi95)), by=station]
metrics <- daily[, .(stations=uniqueN(station), days=uniqueN(date), station_days=.N, daily_total_coverage=mean(by_day$covered), draws=n_draws,
                     mae=mean(abs(predicted-observed)), rmse=sqrt(mean((predicted-observed)^2)),
                     bias=mean(predicted-observed), baseline_mae=mean(abs(baseline-observed)),
                     baseline_rmse=sqrt(mean((baseline-observed)^2)),
                     coverage=mean(observed >= lo95 & observed <= hi95),
                     below=mean(observed < lo95), above=mean(observed > hi95))]
hist_draws <- t(rowsum(t(freq),groups,reorder=FALSE))*100/N
distribution <- data.table(bin=c("0","1-4","5-9","10-19","20-39","40-79","80-159","160-319","320-639","640+"),
  observed=100*tabulate(findInterval(observed,breaks),length(breaks)-1)/N,
  simulated=colMedians(hist_draws), low=colQuantiles(hist_draws,probs=.025),
  high=colQuantiles(hist_draws,probs=.975))
print(ppc)
writeLines(model_file, path("model.txt"))
fwrite(ppc,path("predictive_checks.csv"))
fwrite(replicated,path("replicates.csv"))
fwrite(distribution,path("distribution.csv"))
fwrite(by_station,path("stations.csv"))
fwrite(daily,path("station_days.csv.gz"))

# The highest 1% of point predictions can dominate average error.
n_top <- ceiling(nrow(daily)*0.01)
err <- abs(daily$predicted-daily$observed)
top <- order(daily$predicted, decreasing=TRUE)[seq_len(n_top)]
metrics[, `:=`(median_abs_error=median(err), top_error_share=sum(err[top])/sum(err),
               top_coverage=mean(daily$observed[top]>=daily$lo95[top] &
                                 daily$observed[top]<=daily$hi95[top]))]
fwrite(metrics,path("metrics.csv"))
fwrite(daily[top[1:10]],path("largest_predictions.csv"))
print(metrics)

# Render a one-page summary. The aggregate intervals describe entire simulated
# datasets. Coverage is calculated separately using station-day intervals.
library(grid)
library(ggplot2)
ink <- "#18384C"
blue <- "#116A85"
orange <- "#AE451D"
label <- "Held-out days at training stations"
pdf(path("report.pdf"), width=8.5, height=11, useDingbats=FALSE)
grid.newpage()
txt <- function(x,y,str,size=10,col=ink,bold=FALSE,just="left") {
  grid.text(str,x,y,just=just,gp=gpar(fontsize=size,col=col,fontface=if(bold) "bold" else "plain"))
}
line <- function(y) grid.lines(c(.065,.935),c(y,y),gp=gpar(col="#CBD9E0"))
num <- function(v) formatC(v,format="f",digits=2,big.mark=",")
txt(.065,.955,"CITI BIKE    /    2026    /    EXPERIMENT 2",10,blue,TRUE)
txt(.065,.916,label,22,ink,TRUE)
txt(.065,.88,sprintf("%s stations    |    %d dates    |    %s station-days    |    %d replicated datasets",
    format(metrics$stations,big.mark=","),metrics$days,format(metrics$station_days,big.mark=","),metrics$draws),11)
line(.858)
txt(.065,.83,"Daily departure counts",14,ink,TRUE)
txt(.065,.801,"The interval spans the central 95% of simulated values for each dataset statistic.",10)
tabrow <- function(y,items,bold=FALSE) {
  for (j in 1:4) txt(c(.065,.48,.68,.935)[j],y,items[j],10,if(bold) blue else ink,bold,
                      if(j==1) "left" else "right")
}
tabrow(.765,c("Statistic","Observed","Simulated median","95% interval"),TRUE)
for (k in 1:4) tabrow(.765-.028*k,c(c("Mean","Standard deviation","Zero departures (%)","95th percentile")[k],
  num(ppc$observed[k]),num(ppc$simulated_median[k]),paste(num(ppc$low[k]),"to",num(ppc$high[k]))))
line(.63)
txt(.065,.602,"Prediction error per station-day",14,ink,TRUE)
tabrow(.568,c("Forecast","MAE","RMSE","Mean error"),TRUE)
tabrow(.54,c("Posterior mean",num(metrics$mae),num(metrics$rmse),num(metrics$bias)))
tabrow(.512,c("Previous 28 days",num(metrics$baseline_mae),num(metrics$baseline_rmse),
              num(mean(daily$baseline-daily$observed))))
txt(.065,.478,sprintf("The 95%% predictive intervals covered %.1f%% of observations and %.1f%% in the highest 1%% of forecasts.",
                       100*metrics$coverage,100*metrics$top_coverage),10)
txt(.065,.452,sprintf("The highest 1%% of forecasts accounted for %.1f%% of total absolute error.",100*metrics$top_error_share),10,orange,TRUE)
line(.43)
theme_pp <- theme_minimal(base_size=9)+theme(panel.grid.minor=element_blank(),
   plot.title=element_text(size=11,face="bold",colour=ink),axis.title=element_text(colour=ink))
p1 <- ggplot(distribution,aes(y=factor(bin,levels=rev(bin)))) +
  geom_segment(aes(x=observed,xend=simulated,yend=factor(bin,levels=rev(bin))),colour="#ACB9BD")+
  geom_point(aes(x=observed),colour=blue,size=2)+
  geom_point(aes(x=simulated),colour=orange,shape=17,size=2.2)+
  labs(title="Distribution of daily departures",x="Station-days (%)",y=NULL)+theme_pp
ticks <- c(0,1,5,10,50,100,500,1000)
p2 <- ggplot(by_station,aes(log10(1+actual),log10(1+predicted)))+
  geom_abline(slope=1,intercept=0,colour=orange,linetype=2)+geom_point(colour=blue,alpha=.36,size=1.2)+
  scale_x_continuous(breaks=log10(ticks+1),labels=ticks)+
  scale_y_continuous(breaks=log10(ticks+1),labels=ticks)+
  labs(title="Mean departures by station",x="Observed",y="Predicted")+theme_pp
print(p1,vp=viewport(x=.27,y=.276,width=.435,height=.27))
print(p2,vp=viewport(x=.72,y=.276,width=.44,height=.27))
txt(.065,.121,"Blue circles show observed shares.",9,blue)
txt(.065,.104,"Orange triangles show simulated medians.",9,orange)
txt(.515,.121,"Dashed line shows perfect agreement.",9)
txt(.515,.104,"Both axes use log10(count + 1).",9)
line(.084)
txt(.065,.061,"Each forecast uses the previous 28 observed days and recorded weather. Mean error is predicted minus observed.",8.6)
txt(.065,.043,"We used log(1 + the 28-day mean) and standardized continuous predictors using the 300 training stations.",8.6)
grid.newpage()
txt(.065,.955,"CITI BIKE    /    2026    /    EXPERIMENT 2",10,blue,TRUE)
txt(.065,.916,"Daily totals across eligible stations",21,ink,TRUE)
txt(.065,.878,sprintf("The 95%% intervals covered %d of %d daily totals (%.1f%%).",
                      sum(by_day$covered),nrow(by_day),100*mean(by_day$covered)),11,orange,TRUE)
txt(.065,.85,"Each total includes only stations with a complete preceding 28-day history and observed weather.",9)
by_day[,block:=cumsum(c(TRUE,diff(as.integer(date))!=1L))]
p3 <- ggplot(by_day,aes(as.Date(date),group=block))+
  geom_ribbon(aes(ymin=lo95,ymax=hi95),fill="#8AB7CB",alpha=.6)+
  geom_line(aes(y=predicted),colour=blue,linewidth=.47)+
  geom_point(aes(y=actual),colour=orange,size=.8)+
  scale_x_date(date_breaks="1 month",date_labels="%b")+
  labs(x=NULL,y="Daily departures") + theme_pp
print(p3,vp=viewport(x=.496,y=.69,width=.89,height=.276))
txt(.065,.533,"Orange dots show observed counts. The blue line and band show predicted means and 95% intervals.",9)
line(.51)
txt(.065,.484,"One-day-ahead error by month",14,ink,TRUE)
row6 <- function(y,values,bold=FALSE) {
  for (j in 1:6) txt(c(.065,.235,.399,.57,.772,.935)[j],y,values[j],9.4,
                    if(bold) blue else ink,bold,if(j==1) "left" else "right")
}
row6(.449,c("Month","Dates","Station-days","Model MAE","Baseline MAE","Coverage"),TRUE)
for (i in seq_len(nrow(monthly))) {
  z <- monthly[i]
  row6(.449-.024*i,c(z$month,z$days,format(z$station_days,big.mark=","),
                       num(z$mae),num(z$baseline_mae),sprintf("%.1f%%",100*z$coverage)))
}
line(.14)
txt(.065,.116,"MAE and coverage in this table refer to individual station-days. The baseline uses the prior 28-day mean.",9)
txt(.065,.093,"Dates without trip records appear as gaps. Evaluation resumes after 28 consecutive days of history.",9)
txt(.065,.070,"These simulations condition on recorded weather and recent counts. No model parameters were refitted.",9)
txt(.065,.047,"The daily totals assume independent station counts conditional on a shared posterior draw and predictors.",9)

invisible(dev.off())
invisible(file.copy(path("report.pdf"), paste0(basename(output), "-ppc.pdf"), overwrite=TRUE))
