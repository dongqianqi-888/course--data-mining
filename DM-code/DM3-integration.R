employees<-data.frame(employeeid=c(112,123,432,134),
                     name=c('cici','donna','zahra','mica'),
                     dept=c('it','hr','fin','it'))
salaries<-data.frame(employeeid=c(112,123,321),
                     salary=c(2344,2414,4121),
                     bonus=c(211,421,241))

require(tidyverse)
#full_join
full_join(employees,salaries)
merge(employees,salaries,all=TRUE)

#inner_join
inner_join(employees,salaries)
merge(employees,salaries)

#left join
left_join(employees,salaries)
left_join(salaries,employees)
merge(employees,salaries,all.x=TRUE)

#right join
right_join(employees,salaries)
merge(employees,salaries,all.y=TRUE)

#binding
q1_sale<-data.frame(month=c('jan','feb','mar'),
                    revenue=c(10060,24424,25552))
q2_sale<-data.frame(month=c('apr','may','jun'),
                    revenue=c(31032,37190,39143))

#stack vertical
bind_rows(q1_sale,q2_sale)
rbind(q1_sale,q2_sale)

#column binding
bind_cols(q1_sale,q2_sale)
cbind(q1_sale,q2_sale)

#damian mismatch
sale_usd<-data.frame(produceid=c(1,2,3),
                     amount=c(2421,413,133))
sale_myr<-sale_usd%>%mutate(amount_myr=amount*4.2)

#sructrural mismatch
employees<-data.frame(employeeid=c(112,123,432,134),
                      name=c('d cici','a donna','q zahra','y mica'),
                      dept=c('it','hr','fin','it'))
employees_split<-employees%>%separate(name,into=c('first_name','last_name',sep=' ',extra='merge'))
employees_combine<-employees_split%>%unite('full name','first_name','last_name',sep=' ')

#entity indentification
employees<-data.frame(id=c(112,123,432,134),
                      name=c('cici','donna','zahra','mica'),
                      dept=c('it','hr','fin','it'))
salaries<-data.frame(employeeid=c(112,123,321),
                     salary=c(2344,2414,4121),
                     bonus=c(211,421,241))
full_join(employees,salaries,by=c('id'='employeeid'))
merge(employees,salaries,by.x = 'id',by.y = 'employeeid',all=TRUE)

###practice
dat1<-read.csv('Set1_emp1.csv',skip=1,header = TRUE,strip.white = TRUE)
dat2<-read.csv('Set1_emp2.csv',skip=2,header = TRUE,strip.white = TRUE)
dat1<-dat1%>%unite('name','first.name','last.name',sep=' ')
names(dat1)[6]<-'salary MYR'
names(dat2)[6]<-'salary USD'

#full join
fulldata<-full_join(dat1,dat2)

#filter status
active_data<-filter(fulldata,status=='active')
