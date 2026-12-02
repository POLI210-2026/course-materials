source('R/setup.R')
election_fit <- lm(dv ~ dpres, data=election14)
b <- coef(election_fit)
cor14 <- cor(election14$dv,election14$dpres)
r2 <- summary(election_fit)$r.squared
plot_elections <- ggplot(election14,aes(dpres,dv)) +
  geom_point(alpha=.5,size=1.4,color=col_point) +
  labs(x='Presidential vote (%)',y='House vote (%)')
plot_election_line <- plot_elections + geom_abline(intercept=b[1],slope=b[2],color=col_line,linewidth=1.2)
resid_demo <- election14[c(30,60,90,130,170,210,250,300),] |>
  mutate(fitted=predict(election_fit,newdata=election14[c(30,60,90,130,170,210,250,300),]))
plot_residual_segments <- plot_election_line +
  geom_segment(data=resid_demo,aes(xend=dpres,yend=fitted),color=col_cef,linewidth=1) +
  geom_point(data=resid_demo,color=col_cef,size=2.3)
std <- election14 |> mutate(zx=(dpres-mean(dpres))/sd(dpres),zy=(dv-mean(dv))/sd(dv))
plot_geometry <- ggplot(std,aes(zx,zy)) + geom_point(alpha=.4,size=1.2,color=col_point) +
  geom_hline(yintercept=0,color='grey75') + geom_vline(xintercept=0,color='grey75') +
  geom_abline(data=data.frame(a=0,b=1,label='One SD for one SD'),aes(intercept=a,slope=b,color=label),linetype=2,linewidth=1) +
  geom_abline(data=data.frame(a=0,b=cor14,label='OLS: slope r'),aes(intercept=a,slope=b,color=label),linewidth=1.2) +
  scale_color_manual(values=c('One SD for one SD'=col_alt,'OLS: slope r'=col_line),name=NULL) +
  coord_fixed() + labs(x='Presidential vote (SDs)',y='House vote (SDs)') +
  theme(legend.position='right',legend.text=element_text(size=11))
binned <- election14 |> mutate(bin=cut(dpres,breaks=seq(10,100,10))) |>
  group_by(bin) |> summarise(x=mean(dpres),y=mean(dv),n=n(),.groups='drop')
plot_binned <- plot_elections + geom_point(data=binned,aes(x,y),size=3,color=col_cef) +
  labs(subtitle='Red points: means within 10-point bins')
set.seed(1204)
wait_data <- data.frame(income=20+180*rbeta(500,2,5))
wait_data$wait <- rgamma(nrow(wait_data),shape=8,scale=wait_mean(wait_data$income)/8)
wait_grid <- data.frame(income=seq(20,200,length.out=300))
wait_grid$cef <- wait_mean(wait_grid$income)
lp <- projection(); lp_high <- projection(5,2)
plot_wait_cloud <- ggplot(wait_data,aes(income,wait)) + geom_point(color=col_point,alpha=.3,size=1) +
  labs(x='Household income ($1,000s)',y='Wait (minutes)',subtitle='Hypothetical population and simulated observations')
plot_wait_cef <- plot_wait_cloud + geom_line(data=wait_grid,aes(y=cef,color='True conditional mean'),linewidth=1.3) +
  scale_color_manual(values=c('True conditional mean'=col_cef),name=NULL)
plot_wait_projection <- plot_wait_cloud +
  geom_line(data=wait_grid,aes(y=cef,color='True conditional mean'),linewidth=1.3) +
  geom_abline(data=data.frame(a=lp[1],b=lp[2],label='Population best line'),aes(intercept=a,slope=b,color=label),linewidth=1.3) +
  scale_color_manual(values=c('True conditional mean'=col_cef,'Population best line'=col_line),name=NULL) +
  coord_cartesian(ylim=c(-12,85))
weight_lines <- bind_rows(
  transform(wait_grid,fit=lp[1]+lp[2]*income,population='More lower-income voters'),
  transform(wait_grid,fit=lp_high[1]+lp_high[2]*income,population='More higher-income voters'))
plot_weighting <- ggplot(weight_lines,aes(income,fit,color=population)) + geom_line(linewidth=1.1) +
  geom_line(data=wait_grid,aes(income,cef),inherit.aes=FALSE,color='grey35',linetype=2,linewidth=1) +
  scale_color_manual(values=c('More lower-income voters'=col_line,'More higher-income voters'=col_cef),
    breaks=c('More lower-income voters','More higher-income voters'),name=NULL) +
  labs(x='Income ($1,000s)',y='Wait (minutes)',subtitle='Same dashed CEF; different income distributions')
# Simulated residual patterns, with a common x scale.
set.seed(1205)
x <- seq(0,10,length.out=220)
diagnostic_data <- bind_rows(
  data.frame(x,y=10+2*x+rnorm(length(x),0,2),case='Straight mean, constant spread'),
  data.frame(x,y=10+2*x+.6*(x-5)^2+rnorm(length(x),0,2),case='Curved mean'),
  data.frame(x,y=10+2*x+rnorm(length(x),0,.5+.6*x),case='Straight mean, changing spread')) |>
  group_by(case) |> mutate(residual=residuals(lm(y~x))) |> ungroup()
plot_diagnostics <- ggplot(diagnostic_data,aes(x,residual)) + geom_hline(yintercept=0,color='grey45') +
  geom_point(alpha=.45,size=.9,color=col_point) + geom_smooth(method='loess',se=FALSE,color=col_cef,linewidth=.9) +
  facet_wrap(~case,nrow=1) + labs(x='Predictor X',y='Residual') + theme(strip.text=element_text(size=12))
# Illustration of leverage using a separate, labeled simulated data set.
set.seed(1206)
lev <- data.frame(x=runif(35,20,60),y=0)
lev$y <- 20+.6*lev$x+rnorm(35,0,5)
lev2 <- rbind(lev,data.frame(x=90,y=20))
l0 <- coef(lm(y~x,lev));l1 <- coef(lm(y~x,lev2))
plot_leverage <- ggplot(lev2,aes(x,y)) + geom_point(color=col_point,size=2) +
  geom_point(data=tail(lev2,1),color=col_cef,size=3) +
  geom_abline(data=data.frame(a=l0[1],b=l0[2],label='Without highlighted point'),aes(intercept=a,slope=b,color=label),linewidth=1) +
  geom_abline(data=data.frame(a=l1[1],b=l1[2],label='With highlighted point'),aes(intercept=a,slope=b,color=label),linewidth=1) +
  scale_color_manual(values=c('Without highlighted point'=col_line,'With highlighted point'=col_cef),name=NULL) +
  labs(x='Presidential vote (%)',y='House vote (%)',subtitle='Simulated illustration: sensitivity is a reason to investigate')
pred_grid <- data.frame(dpres=seq(20,90,length.out=150))
ci <- predict(election_fit,pred_grid,interval='confidence');pi <- predict(election_fit,pred_grid,interval='prediction')
interval_data <- cbind(pred_grid,fit=ci[,1],cl=ci[,2],cu=ci[,3],pl=pi[,2],pu=pi[,3])
plot_intervals <- ggplot(interval_data,aes(dpres,fit)) +
  geom_ribbon(aes(ymin=pl,ymax=pu,fill='New district outcome'),alpha=.2) +
  geom_ribbon(aes(ymin=cl,ymax=cu,fill='Conditional mean'),alpha=.65) +
  geom_line(color=col_line,linewidth=1) +
  scale_fill_manual(values=c('New district outcome'='#e4b676','Conditional mean'=col_line),name='95% working-model intervals') +
  labs(x='Presidential vote (%)',y='House vote (%)')
log_fit <- lm(log10(foreign_born)~log10(density),districts)
log_b <- coef(log_fit)
plot_district_raw <- ggplot(districts,aes(density,foreign_born)) + geom_point(alpha=.45,color=col_point,size=1.3) +
  geom_smooth(method='lm',se=FALSE,color=col_line,linewidth=1) +
  scale_y_continuous(labels=scales::label_comma()) + scale_x_continuous(breaks=c(0,20000,40000),labels=scales::label_comma()) +
  labs(x='Residents per square mile',y='Foreign-born count')
plot_district_log <- ggplot(districts,aes(log10(density),log10(foreign_born))) +
  geom_point(alpha=.45,color=col_point,size=1.3) +
  geom_smooth(method='lm',se=FALSE,color=col_line,linewidth=1) +
  labs(x='log10(density)',y='log10(count)')
campaign_fit <- lm(donation~treatment,campaign)
arm_summary <- campaign |> group_by(treatment) |> summarise(n=n(),mean=mean(donation),sd=sd(donation),.groups='drop')
boot_slopes <- bootstrap_difference(campaign)
boot_se <- sd(boot_slopes); boot_ci <- quantile(boot_slopes,c(.025,.975))
welch_se <- sqrt(sum(arm_summary$sd^2/arm_summary$n))
pooled_se <- coef(summary(campaign_fit))['treatment','Std. Error']
plot_campaign <- ggplot(campaign,aes(factor(treatment,labels=c('Plain appeal','Revised appeal')),donation)) +
  geom_boxplot(outlier.shape=NA,fill='#dce8ee',width=.45) +
  geom_jitter(width=.12,height=0,alpha=.35,size=1,color=col_point) +
  stat_summary(fun=mean,geom='point',color=col_cef,size=3.3) + labs(x=NULL,y='Donation ($)',subtitle='Simulated randomized experiment; red points are arm means')
plot_bootstrap <- ggplot(data.frame(slope=boot_slopes),aes(slope)) +
  geom_histogram(bins=35,fill='#81adbe',color='white') +
  geom_vline(xintercept=coef(campaign_fit)[2],color=col_line,linewidth=1) +
  geom_vline(xintercept=boot_ci,color=col_cef,linetype=2,linewidth=1) +
  labs(x='Treatment coefficient ($)',y='Replications',subtitle='Dashed: 2.5th and 97.5th percentiles; solid: observed slope')
