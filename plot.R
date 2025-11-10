install.packages("readxl")
install.packages("ggplot2")
library(readxl)
library(ggplot2)

# Load the data
directory = "/Users/sahilsawant/Desktop/RA/"
folder_name = "Carramore_FOPE_LOG_CO2_NOx_NO_08152023_122303PM_cleaned"
data <- read_excel(paste(directory,folder_name,"/",folder_name,".xlsx",sep=""))
# Remove the first row if it's not needed
data <- data[-1, ]

# Convert columns to the correct data types
data$CO2 <- as.numeric(data$CO2)
data$NOx <- as.numeric(data$NOx)
data$Test.Type <- as.numeric(data$Test.Type)

index <- list(1)
temp_type <- data$Test.Type[1]

change <- list()

for (i in 2:length(data$Test.Type)) {
  if (temp_type != data$Test.Type[i] && (data$Test.Type[i] == 1 || data$Test.Type == 2)) {
    temp_type <- data$Test.Type[i]
    change[length(change)+1] <- i
  }  
}

for (i in 2:length(data$Test.Type)) {
  index[length(index)+1] <- i
  if (temp_type != data$Test.Type[i]) {
    temp_type <- data$Test.Type[i]
    change[length(change)+1] <- i
  }  
}

index

change[2]
y <- c(5,10,15)

print(class(index))
index = 1:4931
plot(index,c(data$CO2),type = "l",col="blue")
lines(index,c(data$NOx),type="l",col="red")
abline(v=change, col="blue")

plot(data$NOx,type = "l",col="green")
par(new=TRUE)
plot(data$CO2,type = "l",col="red")

coeff <- 1
ggplot(data, aes(x=index)) +
  
  geom_line( aes(y=data$CO2)) + 
  geom_line( aes(y=data$NOx/coeff)) + 
  
  scale_y_continuous(
    
    # Features of the first axis
    name = "CO2(ppm)",
    
    # Add a second axis and specify its features
    sec.axis = sec_axis(~.*coeff, name="NOx(ppb)")
  )

class(CO2[1])

library(ggplot2)

library(readxl)

# Load the data
data <- read_excel("/Users/sahilsawant/Desktop/RA/Carramore_FOPE_LOG_CO2_NOx_NO_08152023_122303PM_cleaned/Carramore_FOPE_LOG_CO2_NOx_NO_08152023_122303PM_cleaned.xlsx")
data
# Remove the first row if it's not needed
data <- data[-1, ]

# Convert columns to the correct data types
data$CO2 <- as.numeric(data$CO2)
data$NOx <- as.numeric(data$NOx)
data$Test.Type <- as.factor(data$Test.Type)

# Calculate the means
means_CO2 <- aggregate(CO2 ~ Test.Type, data, mean, na.rm = TRUE)
means_NOx <- aggregate(NOx ~ Test.Type, data, mean, na.rm = TRUE)

print(means_CO2)
print(means_NOx)

# Create the CO2 plot
ggplot(means_CO2, aes(x = Test.Type, y = CO2, fill = Test.Type)) +
  geom_bar(stat = "identity") +
  labs(x = "Test Type", y = "Mean CO2", title = "Mean CO2 by Test Type") + 
  theme_minimal()

# Create the NOx plot

ggplot(means_NOx, aes(x = Test.Type, y = NOx, fill = Test.Type)) +
  geom_bar(stat = "identity") +
  labs(x = "Test Type", y = "Mean NOx", title = "Mean NOx by Test Type") +
  theme_minimal()

