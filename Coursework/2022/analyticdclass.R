#Total Revenue by year
sales
sales %>% gather(key= Quarter, value= Revenue, Qtr_1:Qtr_4) |>
  group_by(Year) |>
  summarise(TotalRevenue = sum(Revenue))

sales %>% gather(key= Quarter, value= Revenue, Qtr_1:Qtr_4) |>
  group_by(Store) |>
  summarise(TotalRevenue = sum(Revenue))

sales %>% gather(key= Quarter, value= Revenue, Qtr_1:Qtr_4) |>
  group_by(Year, Store) |>
  summarise(TotalRevenue = sum(Revenue))

#All prefixes of a string
course <- "CSS544"
str_sub(course, )

