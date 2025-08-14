library(DBI)
library(RMySQL)
library(dplyr)

# Replace the below with your own values
con <- dbConnect(
  MySQL(),
  user = "root",
  password = "mysql123",
  dbname = "supplement_sales",   # use your actual DB name
  host = "localhost",
  port = 3306
)

# Test connection
dbListTables(con)
data <- read.csv("C:/Users/Broker/Downloads/Supplement_Sales_Weekly_Expanded.csv")

# Check the data
head(data)
str(data)

locations <- data %>%
  distinct(Location) %>%
  rename(location_name = Location)

# Confirm structure
str(locations)

locations <- data %>%
  distinct(Location) %>%
  rename(location_name = Location)

# Loop over each row and insert manually
for (i in 1:nrow(locations)) {
  loc <- locations$location_name[i]
  query <- sprintf("INSERT IGNORE INTO Locations (location_name) VALUES ('%s')", dbEscapeStrings(con, loc))
  dbExecute(con, query)
}

platforms <- data %>%
  distinct(Platform) %>%
  rename(platform_name = Platform)

# Insert each platform safely
for (i in 1:nrow(platforms)) {
  plat <- platforms$platform_name[i]
  query <- sprintf("INSERT IGNORE INTO Platforms (platform_name) VALUES ('%s')", dbEscapeStrings(con, plat))
  dbExecute(con, query)
}

products <- data %>%
  select(`Product.Name`, Category) %>%
  distinct() %>%
  rename(product_name = `Product.Name`, category = Category)

# Insert each product safely
for (i in 1:nrow(products)) {
  pname <- dbEscapeStrings(con, products$product_name[i])
  catg <- dbEscapeStrings(con, products$category[i])
  
  query <- sprintf(
    "INSERT IGNORE INTO Products (product_name, category) VALUES ('%s', '%s')",
    pname, catg
  )
  dbExecute(con, query)
}

# Get lookup tables from MySQL
locations_db <- dbReadTable(con, "Locations")
platforms_db <- dbReadTable(con, "Platforms")
products_db <- dbReadTable(con, "Products")

# Step 1: Merge IDs into the dataset
sales_data <- data %>%
  left_join(locations_db, by = c("Location" = "location_name")) %>%
  left_join(platforms_db, by = c("Platform" = "platform_name")) %>%
  left_join(products_db, by = c("Product.Name" = "product_name", "Category" = "category"))


# Step 2: Prepare final sales table
# Assume your CSV has a 'Units.Returned' column
sales_final <- sales_data %>%
  transmute(
    week_start = as.Date(`Date`),
    location_id = location_id,
    platform_id = platform_id,
    product_id = product_id,
    units_sold = as.integer(`Units.Sold`),
    revenue = as.numeric(Revenue),
    units_returned = as.integer(`Units.Returned`)
  )

# Insert each sale including units_returned
for (i in 1:nrow(sales_final)) {
  row <- sales_final[i, ]
  query <- sprintf(
    "INSERT INTO Sales (Date, location_id, platform_id, product_id, units_sold, revenue, units_returned) 
     VALUES ('%s', %d, %d, %d, %d, %.2f, %d)",
    row$week_start,
    row$location_id,
    row$platform_id,
    row$product_id,
    row$units_sold,
    row$revenue,
    row$units_returned
  )
  dbExecute(con, query)
}






   