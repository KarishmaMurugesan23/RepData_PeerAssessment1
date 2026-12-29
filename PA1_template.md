---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---



## Loading and preprocessing the data


```r
if (!file.exists("activity.csv")) unzip("activity.zip")
activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date, format = "%Y-%m-%d")
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format:  ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

## What is mean total number of steps taken per day?

Missing values are ignored in this part. Days with no data are left out rather than counted as zero.


```r
daily <- aggregate(steps ~ date, data = activity, FUN = sum)
head(daily)
```

```
##         date steps
## 1 2012-10-02   126
## 2 2012-10-03 11352
## 3 2012-10-04 12116
## 4 2012-10-05 13294
## 5 2012-10-06 15420
## 6 2012-10-07 11015
```


```r
hist(daily$steps, breaks = 20,
     main = "Total steps per day",
     xlab = "Steps per day", col = "steelblue")
```

![plot of chunk histogram-daily](figure/histogram-daily-1.png)


```r
mean_steps <- mean(daily$steps)
median_steps <- median(daily$steps)
```

The **mean** total number of steps per day is 10766.19 and the **median** is 10765.

## What is the average daily activity pattern?


```r
pattern <- aggregate(steps ~ interval, data = activity, FUN = mean)
plot(pattern$interval, pattern$steps, type = "l",
     main = "Average daily activity pattern",
     xlab = "5-minute interval", ylab = "Average number of steps")
```

![plot of chunk time-series](figure/time-series-1.png)


```r
max_interval <- pattern$interval[which.max(pattern$steps)]
```

On average across all days, interval **835** contains the maximum number of steps.

## Imputing missing values


```r
total_na <- sum(!complete.cases(activity))
```

The total number of rows with missing values is **2304**.

**Strategy:** each missing value is replaced with the mean for that 5-minute interval across all days. This keeps the typical time-of-day pattern.


```r
filled <- activity
missing <- is.na(filled$steps)
filled$steps[missing] <- pattern$steps[match(filled$interval[missing], pattern$interval)]
sum(is.na(filled$steps))
```

```
## [1] 0
```


```r
daily_filled <- aggregate(steps ~ date, data = filled, FUN = sum)
hist(daily_filled$steps, breaks = 20,
     main = "Total steps per day (missing values imputed)",
     xlab = "Steps per day", col = "darkseagreen")
```

![plot of chunk histogram-imputed](figure/histogram-imputed-1.png)


```r
mean_filled <- mean(daily_filled$steps)
median_filled <- median(daily_filled$steps)
comparison <- data.frame(
  data = c("Missing ignored", "Imputed"),
  mean = c(mean_steps, mean_filled),
  median = c(median_steps, median_filled),
  total = c(sum(daily$steps), sum(daily_filled$steps))
)
knitr::kable(comparison, digits = 2, format.args = list(scientific = FALSE))
```



|data            |     mean|   median|    total|
|:---------------|--------:|--------:|--------:|
|Missing ignored | 10766.19| 10765.00| 570608.0|
|Imputed         | 10766.19| 10766.19| 656737.5|

After imputing, the mean changes by 0 steps and the median changes by 1.19 steps. Imputation therefore has very little effect on the estimates of a typical day. It does increase the overall total number of steps, and it adds days near the mean, which makes the centre of the histogram taller.

## Are there differences in activity patterns between weekdays and weekends?


```r
# %u gives 1 (Monday) to 7 (Sunday) and works in any system language
filled$daytype <- factor(ifelse(format(filled$date, "%u") %in% c("6", "7"),
                                "weekend", "weekday"),
                         levels = c("weekday", "weekend"))
table(filled$daytype)
```

```
## 
## weekday weekend 
##   12960    4608
```


```r
by_type <- aggregate(steps ~ interval + daytype, data = filled, FUN = mean)
par(mfrow = c(2, 1), mar = c(4, 4, 2, 1))
for (type in levels(by_type$daytype)) {
  with(by_type[by_type$daytype == type, ],
       plot(interval, steps, type = "l", main = type,
            xlab = "5-minute interval", ylab = "Average number of steps",
            ylim = range(by_type$steps)))
}
```

![plot of chunk panel-plot](figure/panel-plot-1.png)

Weekdays show a sharper peak in the morning. On weekends, activity is spread more evenly through the day.
