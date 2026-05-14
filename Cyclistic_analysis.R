# Cyclistic bike share analysis

#Step 1: LOAD DATA
#Load libraries
library(dplyr)
library(lubridate)
library("tidyr")
library(ggplot2)

#Step 2:CLEAN DATA
#Combine monthly datasets
bike_data<-bind_rows(X202104_divvy_tripdata,
                     X202105_divvy_tripdata,
                     X202106_divvy_tripdata,
                     X202107_divvy_tripdata,
                     X202108_divvy_tripdata,
                     X202109_divvy_tripdata,
                     X202110_divvy_tripdata,
                     X202111_divvy_tripdata,
                     X202112_divvy_tripdata,
                     X202201_divvy_tripdata,
                     X202202_divvy_tripdata
                     ,X202203_divvy_tripdata)

#Create ride length column
bike_data<-bike_data%>%mutate(ride_length=as.numeric(difftime(ended_at,started_at,units = "mins")))
                                                    
#Remove invalid rides
bike_data<-bike_data%>%filter(ride_length>0)


#Remove missing values
bike_data<-bike_data%>%drop_na(start_station_name,end_station_name)

#Remove duplicate rows
bike_data<-distinct(bike_data)

#Check ride length summary
summary(bike_data$ride_length)

#Create date related columns
bike_data<-bike_data%>%mutate(date=as.Date(started_at),
                              month=month(started_at,label = TRUE),
                              day=day(started_at),
                              year=year(started_at),
                              days_of_week=weekdays(started_at))
#Verify member types
table(bike_data$member_casual)

#Step 3: ANALYZE DATA
#Average ride length by member type
bike_data%>%group_by(member_casual)%>%summarise(average_ride=mean(ride_length),
                                                median_ride=median(ride_length),
                                                max_ride=max(ride_length),
                                                min_ride=min(ride_length))
#Rides by weekday
bike_data%>%group_by(member_casual,days_of_week)%>%summarise(number_of_rides=n())

#Average duration by weekday
bike_data%>%group_by(member_casual,days_of_week)%>%summarise(avg_duration=mean(ride_length))

#Bike type usage
bike_data%>%group_by(member_casual,rideable_type)%>%summarise(total_rides=n())

#CREATE VISUALIZATIONS
#Number of rides by member type
ggplot(data = bike_data)+geom_bar(aes(x=member_casual,fill = member_casual,colour = member_casual))

# Rides by weekday
bike_data%>%group_by(member_casual,days_of_week)%>%summarise(number_of_rides=n())%>%
  + ggplot(aes(x=days_of_week,y=number_of_rides,fill = member_casual))+geom_col(position = "dodge")

#Bike type usage
bike_data%>%group_by(member_casual,rideable_type)%>%summarise(total_rides=n())%>%ggplot(aes(x=rideable_type,y=total_rides,fill = member_casual))+geom_col(position = "dodge")
