# ==============================================================================
# Statistics with R Programming - Lab Experiments
# Creating and Manipulating Arrays and Factors for Categorical Data in R
# ==============================================================================

# ------------------------------------------------------------------------------
# PART A: Creating and Manipulating Multi-Dimensional Arrays
# ------------------------------------------------------------------------------
cat("=== PART A: CREATING & MANIPULATING ARRAYS ===\n\n")

# A1. Create a 3D Array (2 Stores x 3 Products x 2 Quarters)
sales_data <- c(
  # Q1 (column-wise: Store_A, Store_B per Product)
  12, 10,  18, 15,  9, 14,
  # Q2
  15, 11,  20, 17, 13, 16
)
sales_arr <- array(
  sales_data,
  dim = c(2, 3, 2),
  dimnames = list(
    Store   = c("Store_A", "Store_B"),
    Product = c("Phone", "Laptop", "Tablet"),
    Quarter = c("Q1", "Q2")
  )
)

cat("A1. 3D Sales Array (2 x 3 x 2):\n")
print(sales_arr)
cat("Dimensions:", dim(sales_arr), "| Length:", length(sales_arr),
    "| is.array:", is.array(sales_arr), "\n")

# A2. Indexing, Slicing & Updating an Element
cat("\nA2. Element [Store_A, Laptop, Q2] before update:",
    sales_arr["Store_A", "Laptop", "Q2"], "\n")
sales_arr["Store_A", "Laptop", "Q2"] <- 22
cat("    Element [Store_A, Laptop, Q2] after update :",
    sales_arr["Store_A", "Laptop", "Q2"], "\n")

cat("\nUpdated Q2 Slice:\n")
print(sales_arr[, , "Q2"])

# A3. Aggregations using apply()
cat("\nA3. Total Sales by Store (margin = 1)  :\n"); print(apply(sales_arr, 1, sum))
cat("    Avg Sales by Product (margin = 2)  :\n"); print(round(apply(sales_arr, 2, mean), 2))
cat("    Total Sales by Quarter (margin = 3):\n"); print(apply(sales_arr, 3, sum))

# ------------------------------------------------------------------------------
# PART B: Creating and Manipulating Factors (Categorical Data)
# ------------------------------------------------------------------------------
cat("\n=== PART B: CREATING & MANIPULATING FACTORS ===\n\n")

# B1. Nominal Factor creation, levels & frequency table
dept <- factor(c("IT", "Sales", "IT", "Finance", "Sales", "IT", "Finance", "Sales"))
cat("B1. Department Factor:\n"); print(dept)
cat("Levels:", paste(levels(dept), collapse = ", "), "| Count:", nlevels(dept), "\n")
cat("Frequency Table:\n"); print(table(dept))

# B2. Adding a new level and modifying an element safely
levels(dept) <- c(levels(dept), "HR")
dept[8] <- "HR"
cat("\nB2. After adding level 'HR' & updating index 8:\n"); print(dept)

# B3. Renaming a level ('IT' -> 'Tech') and dropping unused levels
levels(dept)[levels(dept) == "IT"] <- "Tech"
dept_sub <- droplevels(dept[dept != "HR"])
cat("\nB3. After renaming 'IT' -> 'Tech' & droplevels() without 'HR':\n")
cat("    Levels:", paste(levels(dept_sub), collapse = ", "), "\n")
print(table(dept_sub))

# B4. Ordered Factor creation, comparison & sorting
rating <- factor(
  c("High", "Low", "Excellent", "Medium", "High", "Medium", "Excellent", "High"),
  levels  = c("Low", "Medium", "High", "Excellent"),
  ordered = TRUE
)
cat("\nB4. Performance Rating (Ordered Factor):\n"); print(rating)
cat("Count with Rating >= 'High':", sum(rating >= "High"), "\n")
cat("Sorted Ratings:\n"); print(sort(rating))

# B5. Generating balanced factor levels using gl() & Cross-Tabulation
shift <- gl(n = 2, k = 4, labels = c("Morning", "Evening"))
cat("\nB5. Generated Shift Factor gl(2, 4):\n"); print(shift)
cat("\nCross-Tabulation (Department vs Rating):\n")
print(table(Dept = dept, Rating = rating))
