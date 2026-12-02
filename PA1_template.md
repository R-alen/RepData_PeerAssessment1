---
title: "Reproducible Reseach Project 1"
output: html_document
date: "02-12-2026"
---
# **Introduction**

This assignment uses data collected from an anonymous individual using an activity monitoring device such as Fitbit, Nike Fuelband, or Jawbone Up. The device has collected data at a 5-minute interval throughout the day for 2 months in 2012, October through November. 

The data for this assignment has been downloaded from the course web site. 

Variables in the dataset include:

* steps: Number of steps taken for each 5-minute interval. Missing values are coded as NA.

* date: The recorded date for each 5-minute interval measurement, formatted as YYYY-MM-DD.

* interval: Identifier for each 5-minute interval measurement.

# **Assignment**

The assignment is described in multiple parts with descriptions and questions to be answered, followed by R code used for completing each part. 

### Packages


``` r
library(knitr)
```

```
## Warning: package 'knitr' was built under R version 4.5.3
```

``` r
library(ggplot2)
```

```
## Warning: package 'ggplot2' was built under R version 4.5.3
```

``` r
library(dplyr)
```

```
## Warning: package 'dplyr' was built under R version 4.5.3
```

```
## 
## Attaching package: 'dplyr'
```

```
## The following objects are masked from 'package:stats':
## 
##     filter, lag
```

```
## The following objects are masked from 'package:base':
## 
##     intersect, setdiff, setequal, union
```

### **Reading in Data**


``` r
#Read in the data
unzip("activity.zip")
activity_dt <- read.csv("activity.csv", stringsAsFactors = F)
```

### **What is mean total number of steps taken per day?**

*Missing values can be ignored to answer this question*

1. Make a histogram of the total number of steps taken each day


``` r
#Calculating the total number of steps each day
tot_steps <- aggregate(steps~date, data=activity_dt, FUN=sum)

ggplot(tot_steps, aes(steps)) +
    geom_histogram(fill="skyblue", colour="black") +
    labs(x="Number of steps taken", y="Number of days", title="Number of steps taken each day") +
    theme_classic()
```

```
## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
```

![plot of chunk unnamed-chunk-3](figure/unnamed-chunk-3-1.png)

2. Calculate and report the mean and median total number of steps taken per day


``` r
sum_stat <- activity_dt %>% group_by(date) %>% summarise(mean=mean(steps),
                                             median=median(steps))
```

### **What is the average daily activity pattern?**
1. Make a time series plot (i.e. type = "l") of the 5-minute interval (x-axis) and the average number of steps taken, averaged across all days (y-axis)


``` r
#Calculating the average steps taken for each interval
int_avg <- aggregate(steps~interval, data = activity_dt, FUN=mean)

ggplot(int_avg, aes(interval, steps)) +
    geom_line(colour = "blue") +
    labs(x="Interval (5-minutes)", y="Average amount of steps", title="Average amount of daily steps") +
    theme_classic()
```

![plot of chunk unnamed-chunk-5](figure/unnamed-chunk-5-1.png)

2. Which 5-minute interval, on average across all the days in the dataset, contains the maximum number of steps?


``` r
int_avg[max(int_avg$steps), ]
```

```
##     interval    steps
## 206     1705 56.30189
```

### **Impute Missing Values**

1. Calculate and report the total number of missing values in the dataset (i.e. the total number of rows with NAs)


``` r
#Calculating the total number of missing values in the dataset
activity_dt %>% subset(is.na(steps)) %>% nrow()
```

```
## [1] 2304
```

2. Devise a strategy for filling in all of the missing values in the dataset. The strategy does not need to be sophisticated. For example, you could use the mean/median for that day, or the mean for that 5-minute interval, etc.

*The NA's will be filled in with the mean already calculated from int_avg i.e average for each 5-minute interval*

3. Create a new dataset that is equal to the original dataset but with the missing data filled in.


``` r
#Create working dataset of the original 
wk_activity <- activity_dt

wk_activity$steps[is.na(wk_activity$steps)] <- int_avg$steps[match(wk_activity$interval[is.na(wk_activity$steps)],int_avg$interval)]
```

4. Make a histogram of the total number of steps taken each day and Calculate and report the mean and median total number of steps taken per day. Do these values differ from the estimates from the first part of the assignment? What is the impact of imputing missing data on the estimates of the total daily number of steps?


``` r
#Calculating the mean and median
sum_stat_imp <- wk_activity %>% group_by(date) %>% summarise(mean=mean(steps),
                                                         median=median(steps))

#Calculating the total number of steps taken each day
tot_steps_imp <- aggregate(steps~date, data=wk_activity, FUN=sum)

ggplot(tot_steps_imp, aes(steps)) +
    geom_histogram(fill="skyblue", colour="black") +
    labs(x="Number of steps taken", y="Number of days", title="Number of steps taken each day (after imputation)") +
    theme_classic()
```

```
## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
```

![plot of chunk unnamed-chunk-9](figure/unnamed-chunk-9-1.png)

*The values of the mean and median has increased due to added values when calculating these after imputation. While the imputation gives a more complete set of data, it is not representative of the actual recorded data by the individual, as the imputation in this case assumes that the recorded daily steps is consistent throughout the day.*


``` r
#Calculating the total of averages and medians for non-imputed and imputed for comparison
comp <- data.frame(Comparison=c("Non-Imputed", "Imputed"),
                   mean=c(sum(sum_stat$mean, na.rm = T), sum(sum_stat_imp$mean, na.rm = T)),
                   median=c(sum(sum_stat$median, na.rm = T), sum(sum_stat_imp$median, na.rm = T)))

print(comp)
```

```
##    Comparison     mean   median
## 1 Non-Imputed 1981.278   0.0000
## 2     Imputed 2280.339 272.9057
```

### **Are there differences in activity patterns between weekdays and weekends?**

*The dataset with the imputed values will be used here*

1. Create a new factor variable in the dataset with two levels -- "weekday" and "weekend" indicating whether a given date is a weekday or weekend day.


``` r
#Converting date variable (class character) into class Date
wk_activity$date <- as.Date(wk_activity$date)

#Adding a column with the days of the week
wk_activity$Day <- weekdays(wk_activity$date)

#Adding a column classifying the day as either weekday or weekend
wk_activity$Day_class <- ifelse(wk_activity$Day=="Saturday", "weekend", 
                                ifelse(wk_activity$Day=="sunday", "weekend", "weekday"))

#Converting the variable into a factor
wk_activity$Day_class <- as.factor(wk_activity$Day_class)
```

2. Make a panel plot containing a time series plot (i.e. type = "l") of the 5-minute interval (x-axis) and the average number of steps taken, averaged across all weekday days or weekend days (y-axis). The plot should look something like the following, which was created using simulated data:


``` r
# Calculating the average steps taken for each interval for each weekday or weekend
int_avg_imp <- aggregate(steps~interval + Day_class, data = wk_activity, FUN=mean)

ggplot(int_avg_imp, aes(interval, steps)) +
    geom_line(colour = "blue") +
    facet_wrap(.~Day_class, nrow=2) +
    labs(x="Interval (5-minutes)", y="Average amount of steps", title="Average amount of daily steps") +
    theme_classic()
```

![plot of chunk unnamed-chunk-12](figure/unnamed-chunk-12-1.png)
