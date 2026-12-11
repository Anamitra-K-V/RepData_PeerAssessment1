---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
editor_options: 
  chunk_output_type: console
---


## Loading and preprocessing the data

```r
unzip("activity.zip")
activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date)
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```


## What is mean total number of steps taken per day?


```r
daily <- aggregate(steps ~ date, data = activity, FUN = sum)
hist(daily$steps, breaks = 20,
     main = "Total steps per day", xlab = "Steps")
```

![plot of chunk daily-total](figure/daily-total-1.png)

```r
mean(daily$steps)
```

```
## [1] 10766.19
```

```r
median(daily$steps)
```

```
## [1] 10765
```
The mean total number of steps per day is 10766.19 and the median is 10765.
## What is the average daily activity pattern?

```r
pattern <- aggregate(steps ~ interval, data = activity, FUN = mean)
plot(pattern$interval, pattern$steps, type = "l",
     main = "Average daily activity",
     xlab = "5-minute interval", ylab = "Average steps")
```

![plot of chunk daily-pattern](figure/daily-pattern-1.png)

```r
pattern$interval[which.max(pattern$steps)]
```

```
## [1] 835
```
The 5-minute interval with the highest average number of steps is 835.

## Imputing missing values

```r
sum(is.na(activity$steps))
```

```
## [1] 2304
```

```r
filled <- activity
missing <- is.na(filled$steps)
filled$steps[missing] <- pattern$steps[match(filled$interval[missing], pattern$interval)]
daily2 <- aggregate(steps ~ date, data = filled, FUN = sum)
hist(daily2$steps, breaks = 20,
     main = "Total steps per day (missing values filled)", xlab = "Steps")
```

![plot of chunk impute](figure/impute-1.png)

```r
mean(daily2$steps)
```

```
## [1] 10766.19
```

```r
median(daily2$steps)
```

```
## [1] 10766.19
```
There are 2304 missing values. I filled each one with the average for that 5-minute interval. The mean stayed the same (10766.19), while the median rose slightly from 10765 to 10766.19. The middle bar of the histogram is taller because the filled days have an average total.

## Are there differences in activity patterns between weekdays and weekends?

```r
library(lattice)
filled$daytype <- factor(ifelse(weekdays(filled$date) %in% c("Saturday", "Sunday"),
                                "weekend", "weekday"))
avg <- aggregate(steps ~ interval + daytype, data = filled, FUN = mean)
xyplot(steps ~ interval | daytype, data = avg, type = "l", layout = c(1, 2),
       xlab = "5-minute interval", ylab = "Average steps")
```

![plot of chunk week-pattern](figure/week-pattern-1.png)
On weekdays there is a sharp peak in the morning. On weekends the activity is spread more evenly through the day.
