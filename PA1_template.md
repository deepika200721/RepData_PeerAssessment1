---
title: "Course Project 1 "
output:
  html_document:
    keep_md: true
---


```r
knitr::opts_chunk$set(echo = TRUE)

activity <- read.csv("activity.csv")
activity$date <- as.Date(activity$date)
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

```r
library(dplyr)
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

```r
steps_per_day <- activity %>%
  filter(!is.na(steps)) %>%
  group_by(date) %>%
  summarise(total_steps = sum(steps))
```

```
## `summarise()` ungrouping output (override with `.groups` argument)
```

```r
hist(steps_per_day$total_steps, main = "Histogram of Total Steps per Day", xlab = "Total Steps per Day", col = "lightblue")
```

![](PA1_template_files/figure-html/setup-1.png)<!-- -->

```r
mean(steps_per_day$total_steps)
```

```
## [1] 10766.19
```

```r
median(steps_per_day$total_steps)
```

```
## [1] 10765
```

```r
avg_interval <- activity %>%
  filter(!is.na(steps)) %>%
  group_by(interval) %>%
  summarise(avg_steps = mean(steps))
```

```
## `summarise()` ungrouping output (override with `.groups` argument)
```

```r
plot(avg_interval$interval, avg_interval$avg_steps, type = "l", main = "Average Steps per 5-min Interval", xlab = "5-minute Interval", ylab = "Average Steps")
```

![](PA1_template_files/figure-html/setup-2.png)<!-- -->

```r
avg_interval$interval[which.max(avg_interval$avg_steps)]
```

```
## [1] 835
```

```r
sum(is.na(activity$steps))
```

```
## [1] 2304
```

```r
activity_filled <- activity
for(i in 1:nrow(activity_filled)){
  if(is.na(activity_filled$steps[i])){
    activity_filled$steps[i] <- avg_interval$avg_steps[avg_interval$interval == activity_filled$interval[i]]
  }
}
steps_per_day_filled <- activity_filled %>%
  group_by(date) %>%
  summarise(total_steps = sum(steps))
```

```
## `summarise()` ungrouping output (override with `.groups` argument)
```

```r
hist(steps_per_day_filled$total_steps, main = "Histogram After Imputing", xlab = "Total Steps per Day", col = "lightgreen")
mean(steps_per_day_filled$total_steps)
```

```
## [1] 10766.19
```

```r
median(steps_per_day_filled$total_steps)
```

```
## [1] 10766.19
```

```r
activity_filled$daytype <- ifelse(weekdays(activity_filled$date) %in% c("Saturday","Sunday"), "weekend", "weekday")
activity_filled$daytype <- as.factor(activity_filled$daytype)
avg_daytype <- activity_filled %>%
  group_by(interval, daytype) %>%
  summarise(avg_steps = mean(steps))
```

```
## `summarise()` regrouping output by 'interval' (override with `.groups` argument)
```

```r
library(lattice)
```

![](PA1_template_files/figure-html/setup-3.png)<!-- -->

```r
xyplot(avg_steps ~ interval | daytype, data = avg_daytype, type = "l", layout = c(1,2), main = "Weekday vs Weekend", xlab = "Interval", ylab = "Average Steps")
```

![](PA1_template_files/figure-html/setup-4.png)<!-- -->
