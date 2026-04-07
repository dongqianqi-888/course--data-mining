# wed data mining
# check whether the website allow you to scrap
library(robotstxt)
paths_allowed(path=c('https://en.wikipedia.org/wiki/List_of_Formula_One_drivers'))

# imporve the data from website
library(xml2)
library(rvest)
link<-'https://en.wikipedia.org/wiki/List_of_Formula_One_drivers'
page<-read_html(link)
drivers_f1<-html_element(page,'table.sortable')%>%html_table()
data.frame(drivers_f1)
head(drivers_f1)
tail(drivers_f1)

# data cleaning
drivers_f1<-drivers_f1[-nrow(drivers_f1),]
drivers_f1<-drivers_f1[c(1:4,7:9)]

# cleaning `Drivers' Championships`
drivers_f1$`Drivers' Championships`<-substr(drivers_f1$`Drivers' Championships`,
                                            start=1,stop=1)

# which country has the largest number of f1 championship?
library(tidyverse)
d1<-drivers_f1%>%group_by(Nationality)%>%
  summarise(champion_country=sum(as.double(`Drivers' Championships`)))%>%
  arrange(desc(champion_country))
data.frame(d1)

# who is driver has won the most championship?
d2<-drivers_f1%>%group_by(`Driver name`)%>%
  summarise(champion_driver=sum(as.double(`Drivers' Championships`)))%>%
  arrange(desc(champion_driver))
data.frame(d2)

# relationship between number of wining with race pole position
drivers_f1%>%filter(`Pole positions`>1)%>%
  ggplot(aes(x=as.double(`Pole positions`),
             y=as.double(`Drivers' Championships`)))+
  geom_point(position='jitter')


################################################################################
# process mining
#Mining Web Data

library(bupaR)
library(edeaR)
library(eventdataR)
library(processmapR)
library(xesreadR)
library(petrinetR)
library(daqapo)
library(dplyr)

# example of event-log data
data(patients)
class(patients)
data.frame(patients)

# show the data n term of map process
patients%>%process_map()

# subsetting event-log data-----------------------------------------------------------------
# activity labels
# which patients undergose x-ray and blood test procedures?
p1<-patients%>%filter_activity(c('X-Ray','Blood test'))
unique(p1$patient)

# activity frequency
# which activities have occur more than 300 times
p2<-patients%>%filter_activity_frequency(interval=c(300,1000))%>%
  activities()

# resource labels
unique(patients$employee)
# we want to know activities dose by employee r1 and r4
patients%>%filter_resource(c('r1','r4'))%>%
  resource_frequency(('resource'))
# what kind of activities
p3<-patients%>%filter_resource(c('r1','r4'))
unique(p3$handling)

# resource frequency
# whos employees that handle 200-300 works
patients%>%filter_resource_frequency(interval = c(200,300))%>%
  resources()

# trim cases
# the cases that need 2-5 procedures to finish the process
patients%>%filter_trace_length(interval = c(2,5))%>%traces


# case filtering techniques-----------------------------------------
# throughput time
# which case require 50-100 hour to finish?
p6<-patients%>% filter_throughput_time(interval=c(50,100),units = 'hours')
# which patients involve?
unique(p6$patient)

# trace length
# case start registration and end with X-ray
patients%>%filter_trim(start_activities = 'Registration',
                       end_activities = c('X-Ray','MRI SCAN'))%>%
  process_map(type=performance())

# activity presence
#the trace for cases that require x-ray procedure
patients%>%filter_activity_presence('X-Ray')%>%traces

# trace frequency
# which case hace the trace frequency less than 2 procedures
patients%>%filter_trace_frequency(interval=c(0,2))%>%n_cases()

# control flow analysis----------------------------------------------------------
# activity proportion
patients%>%activity_presence()%>%plot()

# coverage and trace length
patients%>%trace_coverage('trace')%>%plot()

# performance analysis
# processiong time 
patients%>%processing_time('activity')%>%plot()

# throughtput time
patients%>%throughput_time('case')%>%plot()

# idle time
patients%>%idle_time('resource',units='days')%>%plot()

# what type of work done by r2
patients%>%filter_resource(c('r2'))

# organizational analysis--------------------------------------------
# resource frequency
patients%>%resource_frequency('resource')%>%plot()

# resource involvement
patients%>%resource_involvement(level='resource')%>%plot()

# handover of work network
patients%>%resource_map()

# resource precedence matrix
patients%>%resource_matrix()%>%plot()
