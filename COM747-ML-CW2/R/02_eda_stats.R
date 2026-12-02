# COM747 CW2 | Member B: descriptive EDA and inference
# Run from project root: source('R/02_eda_stats.R')
# install.packages(c('data.table','ggplot2','scales','maps'))
required <- c('data.table','ggplot2','scales','maps')
missing <- required[!vapply(required, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) stop('Install packages: ', paste(missing,collapse=', '))
library(data.table); library(ggplot2)
set.seed(747)
p <- 'data/processed'; out <- 'results/eda'; fig <- 'figures'
dir.create(out, recursive=TRUE, showWarnings=FALSE); dir.create(fig, showWarnings=FALSE)
stopifnot(file.exists(file.path(p,'monthly_counts.csv')))
a <- fread(file.path(p,'monthly_counts.csv')); a[, month := as.Date(month)]
stopifnot(all(c('month','force','crime_type','n_crimes') %in% names(a)), all(a$n_crimes >= 0), !anyNA(a))
seasons <- c('Winter','Winter','Spring','Spring','Spring','Summer','Summer','Summer','Autumn','Autumn','Autumn','Winter')
a[,season := factor(seasons[as.integer(format(month,'%m'))], levels=c('Winter','Spring','Summer','Autumn'))]
full_n <- sum(a$n_crimes); asb_n <- a[crime_type=='Anti-social behaviour',sum(n_crimes)]
write_table <- function(x,n) fwrite(x,file.path(out,paste0(n,'.csv')))
counts <- function(col) { z <- a[,.(n=sum(n_crimes)),by=col]; z[,percent:=100*n/full_n]; z[order(-n)] }
ct <- counts('crime_type'); ft <- counts('force'); mt <- counts('month')[order(month)]; st <- counts('season')[order(season)]
write_table(ct,'crime_type_counts');write_table(ft,'force_counts');write_table(mt,'monthly_counts');write_table(st,'season_counts')
write_table(data.table(records=full_n,asb=asb_n,non_asb=full_n-asb_n,months=uniqueN(a$month),forces=uniqueN(a$force),start=min(a$month),end=max(a$month)),'population_summary')
if(file.exists(file.path(p,'logs/outcome_mapping_counts.csv'))){
  om <- fread(file.path(p,'logs/outcome_mapping_counts.csv')); om <- om[,.(n=sum(n)),by=outcome_group];om[,percent:=100*n/sum(n)];write_table(om,'population_outcome_groups_before_lag')
  stopifnot(sum(om$n)==full_n)
}
# Prefer complete mature binary outcomes; sample fallback has no year/date.
full_path <- file.path(p,'crimes_clean.rds'); sample_path <- file.path(p,'model_data_factors.rds')
if(file.exists(full_path)) { d <- as.data.table(readRDS(full_path)); scope <- 'Full cleaned population, eligible mature outcomes'; geo <- d[,.(longitude,latitude)]; d <- d[!is.na(action_taken)] } else { stopifnot(file.exists(sample_path)); d <- as.data.table(readRDS(sample_path)); scope <- 'Stratified modelling sample, eligible mature outcomes'; geo <- d[,.(longitude,latitude)] }
stopifnot(all(c('action_taken','crime_type','force','season','month_num','longitude','latitude') %in% names(d)), !anyNA(d[,.(action_taken,crime_type,force,season,month_num)]), all(d$action_taken %in% c(0,1)), uniqueN(d$action_taken)==2)
d[,action_taken:=as.integer(as.character(action_taken))]; d[,outcome:=factor(action_taken,levels=c(0,1),labels=c('No action','Action taken'))]
summary <- d[,.(n=.N,action=sum(action_taken),no_action=sum(1-action_taken),action_percent=100*mean(action_taken),no_action_percent=100*mean(1-action_taken))]; summary[,scope:=scope];write_table(summary,'binary_outcome_summary')
# Wilson intervals describe sampling uncertainty under independent observations.
rate_table <- function(col){ z <- d[,.(n=.N,action=sum(action_taken)),by=col]; z[,no_action:=n-action]; z[,rate:=action/n]; q<-qnorm(.975); z[,lower:=(rate+q^2/(2*n)-q*sqrt(rate*(1-rate)/n+q^2/(4*n^2)))/(1+q^2/n)];z[,upper:=(rate+q^2/(2*n)+q*sqrt(rate*(1-rate)/n+q^2/(4*n^2)))/(1+q^2/n)];z[order(-rate)] }
for(col in c('crime_type','force','season','month_num')) write_table(rate_table(col),paste0('outcomes_by_',col))
if('month' %in% names(d)) write_table(rate_table('month'),'outcomes_by_calendar_month')
# Pearson chi-square and Cramer's V; adjust three primary tests using Holm.
vars <- c('crime_type','force','season'); tests <- rbindlist(lapply(vars,function(v){tab<-table(d[[v]],d$outcome); fit<-chisq.test(tab,correct=FALSE); write_table(as.data.table(as.table(fit$stdres)),paste0('standardised_residuals_',v));data.table(variable=v,n=sum(tab),chi_square=unname(fit$statistic),df=unname(fit$parameter),p=fit$p.value,cramers_v=sqrt(unname(fit$statistic)/(sum(tab)*min(nrow(tab)-1,ncol(tab)-1))),min_expected=min(fit$expected),percent_expected_under_5=100*mean(fit$expected<5))}));tests[,p_holm:=p.adjust(p,'holm')]; tests[,decision:=ifelse(p_holm<.05,'Reject H0','Do not reject H0')];write_table(tests,'hypothesis_tests')
# Optional adjusted inference: not predictive evaluation; associations only.
fit <- glm(action_taken~crime_type+force+season,data=d,family=binomial()); co<-as.data.table(summary(fit)$coefficients,keep.rownames='term');setnames(co,c('term','estimate','se','z','p'));co[,`:=`(odds_ratio=exp(estimate),lower=exp(estimate-1.96*se),upper=exp(estimate+1.96*se))];write_table(co,'adjusted_logistic_associations')
base <- theme_minimal(base_size=12)+theme(plot.title.position='plot',plot.caption=element_text(hjust=0),panel.grid.minor=element_blank())
save <- function(g,name,w=10,h=6) ggsave(file.path(fig,paste0(name,'.png')),g,width=w,height=h,dpi=300,bg='white')
cap <- 'Source: data.police.uk; Member A cleaned aggregate; includes ASB.'
save(ggplot(ct,aes(reorder(crime_type,n),n))+geom_col(fill='#25678A')+coord_flip()+scale_y_continuous(labels=scales::comma)+labs(title='Crime and ASB distribution',x=NULL,y='Recorded incidents',caption=cap)+base,'01_crime_type_distribution',10,7)
save(ggplot(mt,aes(month,n))+geom_line(colour='#25678A',linewidth=1)+geom_point(size=1.4)+scale_y_continuous(labels=scales::comma)+labs(title='Monthly recorded incidents',x=NULL,y='Recorded incidents',caption=cap)+base,'02_monthly_trends')
save(ggplot(head(ft,10),aes(reorder(force,n),n))+geom_col(fill='#25678A')+coord_flip()+scale_y_continuous(labels=scales::comma)+labs(title='Top ten police forces by incident count',x=NULL,y='Recorded incidents',caption=cap)+base,'03_police_force_counts')
save(ggplot(st,aes(season,n))+geom_col(fill='#25678A')+scale_y_continuous(labels=scales::comma)+labs(title='Seasonal recorded incidents',x=NULL,y='Recorded incidents',caption=cap)+base,'04_seasonal_counts')
for(v in c('crime_type','force','season','month_num')) { z<-rate_table(v); z[,category:=as.character(get(v))]; if(v=='season') z[,category:=factor(category,levels=c('Winter','Spring','Summer','Autumn'))] else if(v=='month_num') z[,category:=factor(category,levels=as.character(1:12),labels=month.abb)] else z[,category:=reorder(category,rate)]; long<-melt(z,id.vars='category',measure.vars=c('no_action','action'),variable.name='outcome',value.name='n'); long[,outcome:=factor(outcome,levels=c('no_action','action'),labels=c('No action','Action taken'))]; g<-ggplot(long,aes(category,n,fill=outcome))+geom_col(position='fill')+scale_y_continuous(labels=scales::percent)+scale_fill_manual(values=c('#B6C1CA','#25678A'))+labs(title=paste('Police action by',gsub('_',' ',v)),x=NULL,y='Share of eligible records',fill=NULL,caption=scope)+base; if(v %in% c('crime_type','force'))g<-g+coord_flip();save(g,paste0('05_action_by_',v),10,if(v=='force')12 else 7) }
# Density of recorded locations, not population-adjusted risk. Anonymised points.
geo <- geo[is.finite(longitude)&is.finite(latitude)]; if(nrow(geo)>250000) geo<-geo[sample.int(.N,250000)]
uk <- map_data('world',region='UK');save(ggplot()+geom_polygon(data=uk,aes(long,lat,group=group),fill='grey95',colour='grey65',linewidth=.2)+stat_bin_2d(data=geo,aes(longitude,latitude),bins=90)+scale_fill_viridis_c(trans='log10',labels=scales::comma)+coord_quickmap(xlim=c(-6.5,1.8),ylim=c(49.8,55.9),expand=FALSE)+labs(title='Geographical concentration of recorded locations',x='Longitude',y='Latitude',fill='Records/bin',caption=paste(scope,'; up to 250,000 locations; approximate coordinates.'))+base,'06_geographical_density',8,9)
writeLines(c(scope,paste('Full cleaned records:',full_n),paste('Analysis rows:',nrow(d)),capture.output(print(summary)),capture.output(print(tests)),capture.output(sessionInfo())),file.path(out,'analysis_summary.txt'))
print(summary);print(tests);message('EDA complete. See figures/ and results/eda/.')
