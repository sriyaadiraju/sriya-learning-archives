#!/usr/bin/env python
# coding: utf-8

# In[1]:


import csv


# In[11]:


#1 read the dataset csv file as a list of lines (using ”readlines” command)
with open("~/Downloads/Homework 1-2/europe_population.csv", "r") as file:
    contents = file.readlines()
    for line in contents:
        print(line)
    


# In[16]:


#2 for the first year, rank the countries/cities (from best to worst) in terms of surviving the first year of life

with open("~/Downloads/Homework 1-2/europe_population.csv") as file:
    csv_reader = csv.reader(file)
    headers = next(csv_reader)
    next(csv_reader)
    third_row = next(csv_reader)
    sorted_row = sorted(range(len(third_row)), key=lambda i: third_row[i], reverse=True)
    print("Original row: ", third_row)
    print("Sorted row: ", [headers[i] + ': ' + third_row[i] for i in sorted_row])


# In[33]:


#3 or every place and every year compute the annual death rate of the population and write the results to an output file (call it ”europe population death rates.csv”

def diff(row1, row2):
    return [abs(int(row2[i]) - int(row1[i])) for i in range(len(row1))]

with open("~/Downloads/Homework 1-2/europe_population.csv", "r") as file:
    csv_reader = csv.reader(file)
    headers = next(csv_reader)
    previous_row = next(csv_reader)
    for current_row in csv_reader:
        difference = diff(previous_row, current_row)
        with open("~/Downloads/Homework 1-2/Europe_population_death_rate.csv", "a") as out_file:
            writer = csv.writer(out_file)
            writer.writerow(difference)
        previous_row = current_row


# In[40]:


#4 compute three measures of average death rates (over 90 years) for each place (express the result as a percentage rounded to two decimal points):
# (a) average of annual death rates


import csv

# Open the CSV file
with open('~/Downloads/Homework 1-2/europe.death.data1.csv', 'r') as file:
    reader = csv.reader(file)

    # Get the header row
    header = next(reader)

    # Initialize a list to hold the data
    data = []

    # Iterate over the rows
    for row in reader:
        # Append the row data to the data list
        data.append([float(val) for val in row])

    # Transpose the data so that columns become rows
    data = list(map(list, zip(*data)))

    # Iterate over the columns
    for i, column in enumerate(data):
        # Find the average of the column
        average = sum(column) / len(column)
        print(f'The average of {header[i]} is {average}')


# In[41]:


import csv

# (b) median of annual death rate


# Open the CSV file
with open('~/Downloads/Homework 1-2/europe.death.data1.csv', 'r') as file:
    reader = csv.reader(file)
    # Get the header row
    header = next(reader)

    # Initialize a list to hold the data
    data = []

    # Iterate over the rows
    for row in reader:
        # Append the row data to the data list
        data.append([float(val) for val in row])

    # Transpose the data so that columns become rows
    data = list(map(list, zip(*data)))

    # Iterate over the columns
    for i, column in enumerate(data):
        # sort the list
        column.sort()
        # find the length of the column
        n = len(column)
        # Find the median of the column
        if n % 2 == 0:
            median = (column[n//2] + column[n//2 - 1]) / 2
        else:
            median = column[n//2]
        print(f'The median of {header[i]} is {median}')


# In[7]:


import csv
import math

# (c) ”annualized” death rate r: if S is the starting popula- tion, E ending population, then this rate r for n years is computed from
    #E = S(1 + r)n

def find_rate(S, E, n):
    return (math.pow(E / S, 1 / n) - 1)

with open("~/Downloads/Homework 1-2/europe.death.data1.csv") as file:
    csv_reader = csv.reader(file)
    headers = next(csv_reader)
    num_columns = len(headers)
    rows = list(csv_reader)
    n = len(rows)
    for i in range(1, num_columns):
        E = int(rows[-1][i])
        S = 1000
        r = find_rate(S, E, n)
        print("Annualized Death Rate for country '{}' is: {}".format(headers[i], r))


# In[8]:


#5 Which places had the highest average, median, and annu-alized death rates?

print("The place that has the highest --> Average: Vaud, Median: Holland, France and Vaud, Annualized death rate: Vienna, Berlin, London, Norwich, Breflaw ")


# In[ ]:


# 6 which places had the lowest average, median, and annual- ized death rates?


# In[9]:


# 7 for every age (¿1) and every place, assign ”+” if the death rate for that year if greater or equal to the death rate in the previous year. Assign ”-” if the death rate for that year is less (i.e., decreased) than the death rate in the previous year. With these labels, every place is assigned a sequence like ”++−−−+−···−+. For each such sequence, compute the following statistics and put the results in the table
import csv

def compare_rows(previous_row, current_row):
    sign_list = []
    for i in range(len(previous_row)):
        if current_row[i] >= previous_row[i]:
            sign_list.append("+")
        else:
            sign_list.append("-")
    return sign_list

with open("~/Downloads/Homework 1-2/europe.death.data1.csv", "r") as input_file:
    reader = csv.reader(input_file)
    header = next(reader)
    previous_row = next(reader)
    sign_rows = [compare_rows(previous_row, current_row) for current_row in reader]

with open("~/Downloads/Homework 1-2/population.question7.output.csv", "w") as output_file:
    writer = csv.writer(output_file)
    writer.writerow(header)
    for sign_row in sign_rows:
        writer.writerow(sign_row)


# In[ ]:





# In[ ]:





# In[ ]:




