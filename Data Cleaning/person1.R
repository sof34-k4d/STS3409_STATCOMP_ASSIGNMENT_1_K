

# STS3409 GA1: Hanoi daily climate data
dir.create("output", showWarnings=FALSE)
dir.create("output/figures", showWarnings=FALSE)

variables <- c(temperature="Tair_f_tavg", precipitation="Rainf_f_tavg", wind_speed="Wind_f_tavg")
units <- c(temperature="deg C",precipitation="mm/day",wind_speed="m/s")
d <- data.frame(date=seq(as.Date("1950-01-01"),as.Date("2014-12-30"),by="day"))
files <- list.files("raw",pattern="[.]csv$",full.names=TRUE,ignore.case=TRUE)
read_nasa <- function(path) {
  rows <- grep('^\\s*"?[0-9]{4}-[0-9]{2}-[0-9]{2}',readLines(path,warn=FALSE),value=TRUE)
  if (!length(rows)) stop("No daily data found: ",path)
  a <- read.csv(text=paste(rows,collapse="\n"),header=FALSE,colClasses="character")
  if(ncol(a)!=2) stop("Expected date and one measurement: ",path)
  x <- suppressWarnings(as.numeric(a[[2]]))
  x[!is.finite(x)|x<=-9999] <- NA_real_
  data.frame(date=as.Date(substr(a[[1]],1,10)),value=x)
}
for (v in names(variables)) {
  paths <- files[grepl(variables[[v]],basename(files),fixed=TRUE)]
  if (!length(paths)) stop("Missing CSV for ",v)
  a <- unique(do.call(rbind,lapply(paths,read_nasa)))
  if(anyDuplicated(a$date)) stop("Conflicting duplicate dates: ",v)
  x <- a$value[match(d$date,a$date)]
  if(v=="temperature") x <- x-273.15
  if(v=="precipitation") x <- x*86400
  if(v=="temperature" && any(x< -90|x>65,na.rm=TRUE)) stop("Check temperature units")
  if(v!="temperature" && any(x<0,na.rm=TRUE)) stop("Check negative values")
  d[[v]] <- x
}
d$year <- as.integer(format(d$date,"%Y"))
d$month <- as.integer(format(d$date,"%m"))
d$season <- c("DJF","DJF","MAM","MAM","MAM","JJA","JJA","JJA","SON","SON","SON","DJF")[d$month]
quality <- do.call(rbind,lapply(names(variables),function(v) {
  x <- d[[v]]
  data.frame(variable=v,valid_days=sum(!is.na(x)),missing_days=sum(is.na(x)),coverage=mean(!is.na(x))*100)
}))
write.csv(quality,"output/data_quality.csv",row.names=FALSE)
print(quality)
if(any(quality$valid_days<18250)) stop("Minimum 18,250 valid days per variable not met")
write.csv(d,"output/hanoi_climate_daily.csv",row.names=FALSE,na="")
stats <- do.call(rbind,lapply(names(variables),function(v) {
  x <- na.omit(d[[v]])
  z <- x-mean(x)
  data.frame(variable=v,unit=units[[v]],n=length(x),mean=mean(x),sd=sd(x),minimum=min(x),median=median(x),maximum=max(x),skewness=mean(z^3)/mean(z^2)^1.5,zero_percent=mean(x==0)*100)
}))
write.csv(stats,"output/descriptive_statistics.csv",row.names=FALSE)
monthly <- aggregate(d[names(variables)],list(month=d$month),mean,na.rm=TRUE)
write.csv(monthly,"output/monthly_climatology.csv",row.names=FALSE)
write.csv(aggregate(d[names(variables)],list(season=d$season),mean,na.rm=TRUE),"output/seasonal_climatology.csv",row.names=FALSE)
write.csv(aggregate(d[names(variables)],list(year=d$year),mean,na.rm=TRUE),"output/annual_means.csv",row.names=FALSE)
lag_stats <- data.frame()
for(v in names(variables)) {
  x <- d[[v]]
  anomaly <- x-ave(x,d$month,FUN=function(y) mean(y,na.rm=TRUE))
  lag1 <- function(y) cor(y[-length(y)],y[-1],use="complete.obs")
  lag_stats <- rbind(lag_stats,data.frame(variable=v,raw_lag1=lag1(x),anomaly_lag1=lag1(anomaly)))
  png(file.path("output/figures",paste0(v,"_eda.png")),width=1800,height=1400,res=180)
  par(mfrow=c(2,2),mar=c(5,4,3,1))
  plot(d$date,x,type="l",col="steelblue",xlab="Date",ylab=units[[v]],main="Daily time series")
  hist(x,breaks=50,col="lightblue",main="Histogram",xlab=units[[v]])
  plot(monthly$month,monthly[[v]],type="b",xlab="Month",ylab=units[[v]],main="Monthly climatology")
  acf(anomaly,lag.max=60,na.action=na.pass,main="ACF: monthly anomalies")
  dev.off()
}
write.csv(lag_stats,"output/autocorrelation.csv",row.names=FALSE)
