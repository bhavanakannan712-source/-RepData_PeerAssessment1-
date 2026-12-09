---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---


## Loading and preprocessing the data:

```r
unzip("activity.zip")
activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date)
str(activity)
```

```
## 'data.frame':	17568 obs. of  3 variables:
##  $ steps   : int  NA NA NA NA NA NA NA NA NA NA ...
##  $ date    : Date, format: "2012-10-01" "2012-10-01" ...
##  $ interval: int  0 5 10 15 20 25 30 35 40 45 ...
```

```r
head(activity)
```

```
##   steps       date interval
## 1    NA 2012-10-01        0
## 2    NA 2012-10-01        5
## 3    NA 2012-10-01       10
## 4    NA 2012-10-01       15
## 5    NA 2012-10-01       20
## 6    NA 2012-10-01       25
```


## What is mean total number of steps taken per day?

```r
steps_per_day <- aggregate(steps ~ date, activity, sum, na.rm = TRUE)
hist(steps_per_day$steps, main = "Total Steps per Day", xlab = "Steps")
```

![](PA1_files/figure-html/unnamed-chunk-2-1.png)<!-- -->

```r
mean(steps_per_day$steps)
```

```
## [1] 10766.19
```

```r
median(steps_per_day$steps)
```

```
## [1] 10765
```


## What is the average daily activity pattern?

```r
avg_interval <- aggregate(steps ~ interval, activity, mean, na.rm = TRUE)
plot(avg_interval$interval, avg_interval$steps, type = "l", xlab = "Interval", ylab = "Average Steps")
```

![](PA1_files/figure-html/unnamed-chunk-3-1.png)<!-- -->

```r
avg_interval[which.max(avg_interval$steps), ]
```

```
##     interval    steps
## 104      835 206.1698
```
```



## Imputing missing values

```r
sum(is.na(activity$steps))
```

```
## [1] 2304
```

```r
activity_filled <- activity
for (i in 1:nrow(activity_filled)) {
  if (is.na(activity_filled$steps[i])) {
    activity_filled$steps[i] <- avg_interval$steps[avg_interval$interval == activity_filled$interval[i]]
  }
}
steps_filled <- aggregate(steps ~ date, activity_filled, sum)
hist(steps_filled$steps, main = "Total Steps per Day (Filled)", xlab = "Steps")
```

![](PA1_files/figure-html/unnamed-chunk-4-1.png)<!-- -->

```r
mean(steps_filled$steps)
```

```
## [1] 10766.19
```

```r
median(steps_filled$steps)
```

```
## [1] 10766.19
```


## Are there differences in activity patterns between weekdays and weekends?

```r
activity_filled$daytype <- ifelse(weekdays(activity_filled$date) %in% c("Saturday", "Sunday"), "weekend", "weekday")
activity_filled$daytype <- factor(activity_filled$daytype)
avg_daytype <- aggregate(steps ~ interval + daytype, activity_filled, mean)
library(lattice)
xyplot(steps ~ interval | daytype, avg_daytype, type = "l", layout = c(1, 2), xlab = "Interval", ylab = "Average Steps")
```

![](PA1_files/figure-html/unnamed-chunk-5-1.png)<!-- -->
        
