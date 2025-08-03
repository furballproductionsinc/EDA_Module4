---
title: "Reproducible Research: Peer Assessment 1"
output: 
  html_document:
    keep_md: true
---

## Notes

Note: the data "activity.csv" should be in the same folder as this file

Note: the histograms are transparent and best viewed on a white background

Note: we'll need the lattice library for the final plot, it's inlined below

Note: this script does not put anything into the "figure" directory

## Loading and preprocessing the data

First we read in the raw data, and convert the date field using as.Date()


``` r
act <- read.csv("activity.csv")
act$date <- as.Date(act$date,"%Y-%m-%d")
```

## What is mean total number of steps taken per day?

Next we create an aggregate data frame by date, display the mean and variance,
and plot a histogram of the number of steps


``` r
sbd <- aggregate(steps ~ date, data=act, sum)
summary(sbd)
```

```
##       date                steps      
##  Min.   :2012-10-02   Min.   :   41  
##  1st Qu.:2012-10-16   1st Qu.: 8841  
##  Median :2012-10-29   Median :10765  
##  Mean   :2012-10-30   Mean   :10766  
##  3rd Qu.:2012-11-16   3rd Qu.:13294  
##  Max.   :2012-11-29   Max.   :21194
```

``` r
hist(sbd$steps,xlab="Steps",main="Total Steps Per Day")
```

![](PA1_template_files/figure-html/unnamed-chunk-2-1.png)<!-- -->

From this we see the mean number of steps taken each day is 10766,
and the median is 10765

## What is the average daily activity pattern?

Next we average by interval, and plot the results


``` r
sbi <- aggregate(steps ~ interval, data=act, mean)
plot(sbi$interval, sbi$steps, type="l", xlab="Interval", ylab="Steps", main="Average Daily Activity Pattern")
```

![](PA1_template_files/figure-html/unnamed-chunk-3-1.png)<!-- -->

And, by inspection the largest value is slightly north of 206,
so we pull out the index of this largest entry


``` r
max(sbi$steps)
```

```
## [1] 206.1698
```

``` r
which(sbi$steps > 206)
```

```
## [1] 104
```

Our largest value is at index 104


## Imputing missing values

Next we replace the NA's in the "steps" column. The strategy we choose
is to use the mean for the chosen interval, and we put the results into
a new data frame called act2


``` r
hasna <- is.na(act$steps)
sum(hasna)
```

```
## [1] 2304
```

``` r
act2 <- act
sbi2a <- sbi$steps[is.na(act2$steps)]
act2$steps[is.na(act2$steps)] <- sbi2a
```

And we want to plot each day as before, so we create a new frame
containing the sum by date , summarize it, and plot the histogram


``` r
sbi2 <- aggregate(steps ~ date, data=act2, sum)
summary(sbi2)
```

```
##       date                steps      
##  Min.   :2012-10-01   Min.   :   41  
##  1st Qu.:2012-10-15   1st Qu.: 8860  
##  Median :2012-10-28   Median :10766  
##  Mean   :2012-10-30   Mean   :10766  
##  3rd Qu.:2012-11-15   3rd Qu.:13191  
##  Max.   :2012-11-29   Max.   :21194
```

``` r
hist(sbi2$steps,xlab="Steps per Day",main="Imputed Total Steps per Day")
```

![](PA1_template_files/figure-html/unnamed-chunk-6-1.png)<!-- -->

We can see that the mean has not changed appreciatively, and the
median has not changed at all.

## Are there differences in activity patterns between weekdays and weekends?

To answer this question, we first add a "weekend" factor to the act2 table,
as follows:


``` r
act2$weekday <- weekdays(act2$date,abbreviate=TRUE)
act2$weekend <- as.factor(act2$weekday == "Sat" | act2$weekday == "Sun")
```

Now we subset the frame by weekday or not weekday

act3 will contain our weekends
act4 will contain our weekdays


``` r
act3 <- subset(act2,weekend==TRUE)
act4 <- subset(act2,weekend==FALSE)

sbi3 <- aggregate(steps~interval, data=act3, mean)
sbi4 <- aggregate(steps~interval, data=act4, mean)

sbi3$weekend="Weekends"
sbi4$weekend="Weekdays"

sbi5 <- rbind(sbi3,sbi4)

library(lattice)
```

```
## Warning: package 'lattice' was built under R version 4.5.1
```

``` r
xyplot(sbi5$steps ~ sbi5$interval | sbi5$weekend, layout=c(1,2), type="l", xlab="Interval", ylab="Steps", main="Weekends vs Weekdays")
```

![](PA1_template_files/figure-html/unnamed-chunk-8-1.png)<!-- -->

