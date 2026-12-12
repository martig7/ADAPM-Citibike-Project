library(ggplot2)

plot_traces <- function(traces, station) {
  bayesplot::mcmc_trace(traces,facet_args=list(ncol=1)) +
    ggplot2::labs(title=paste("Station",station),x="Post-warmup iteration")
}

plot_pooled_trace <- function(employment) {
  bayesplot::mcmc_trace(employment,facet_args=list(ncol=2)) +
    ggplot2::labs(x="Post-warmup iteration")
}

plot_slope_chart <- function(points2) {
  ggplot2::ggplot(points2,ggplot2::aes(y=predictor)) +
    ggplot2::geom_vline(xintercept=0,colour="grey65",linetype=2) +
    ggplot2::geom_segment(ggplot2::aes(x=first,xend=second,yend=predictor),colour="grey60") +
    ggplot2::geom_point(ggplot2::aes(x=first,colour="Hierarchical"),size=2.6) +
    ggplot2::geom_point(ggplot2::aes(x=second,colour="Pooled"),size=2.6,shape=17) +
    ggplot2::scale_colour_manual(values=c(Hierarchical="#174963",Pooled="#B74919")) +
    ggplot2::labs(x="Posterior mean of log-count coefficient",y=NULL,colour=NULL) +
    ggplot2::theme_minimal(base_size=10) +
    ggplot2::theme(legend.position="top",panel.grid.minor=ggplot2::element_blank())
}

plot_station_comparison <- function(pts) {
  ggplot(pts,aes(actual,predicted)) +
    geom_abline(slope=1,intercept=0,colour="#B74919",linewidth=.6)+
    geom_point(size=1,alpha=.45,colour="#174963")+
    facet_wrap(~group,nrow=1)+coord_equal()+
    labs(x="Observed daily mean",y="Predicted daily mean")+
    theme_minimal(base_size=10)+theme(panel.grid.minor=element_blank(),
      strip.text=element_text(face="bold",colour="#174963"))
}

plot_daily_totals <- function(tot) {
  ggplot(tot,aes(date,group=block)) +
    geom_ribbon(aes(ymin=lo95,ymax=hi95),fill="#8AB7CB",alpha=.65) +
    geom_line(aes(y=predicted),colour="#174963",linewidth=.45) +
    geom_point(aes(y=actual),colour="#B74919",size=.8) +
    scale_x_date(date_breaks="1 month",date_labels="%b") +
    scale_y_continuous(labels=scales::label_comma()) +
    labs(x=NULL,y="Daily departures") +
    theme_minimal(base_size=10) + theme(panel.grid.minor=element_blank())
}
