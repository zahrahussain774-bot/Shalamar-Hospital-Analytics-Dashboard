# ============================================================
# SHALAMAR HOSPITAL - SYNTHETIC DATA
# ============================================================

# ------------------------------------------------------------
# 1. GENERAL SETTINGS AND HELPER FUNCTIONS
# ------------------------------------------------------------

set.seed(123)  # Reproducible synthetic data

start_date <- as.Date("2025-01-01")
end_date   <- as.Date("2026-12-01")

date_pool <- seq(start_date, end_date, by = "day")

pick <- function(values, n, prob = NULL) {
  values[sample(seq_along(values), size = n, replace = TRUE, prob = prob)]
}

random_dates <- function(n) {
  sample(date_pool, size = n, replace = TRUE)
}

first_names <- c(
  "Ayesha", "Fatima", "Zainab", "Maryam", "Hania", "Ali", "Ahmed",
  "Usman", "Hamza", "Bilal", "Sara", "Hassan", "Noor", "Mahnoor",
  "Hira", "Abdullah", "Maham", "Ibrahim", "Dua", "Saad"
)

last_names <- c(
  "Khan", "Malik", "Ahmed", "Hussain", "Sheikh", "Butt", "Rana",
  "Qureshi", "Shah", "Chaudhry", "Siddiqui", "Iqbal", "Javed"
)

make_names <- function(n) {
  paste(
    pick(first_names, n),
    pick(last_names, n)
  )
}

department_names <- c(
  "Cardiology",
  "Neurology",
  "General Medicine",
  "General Surgery",
  "Orthopedics",
  "Pediatrics",
  "Gynecology",
  "Dermatology",
  "ENT",
  "Emergency"
)

cities <- c(
  "Lahore", "Kasur", "Sheikhupura", "Gujranwala", "Faisalabad",
  "Sialkot", "Okara", "Multan", "Sahiwal", "Nankana Sahib"
)


# ============================================================
# 2. PATIENTS DATASET
# ============================================================

n_patients <- 500

patient_age <- round(rnorm(n_patients, mean = 38, sd = 22))
patient_age <- pmin(pmax(patient_age, 0), 92)

Patients <- data.frame(
  Patient_ID = 1001:(1000 + n_patients),
  Patient_Name = make_names(n_patients),
  Age = patient_age,
  Gender = pick(
    c("Female", "Male", "Other"),
    n_patients,
    prob = c(0.49, 0.50, 0.01)
  ),
  City = pick(
    cities,
    n_patients,
    prob = c(0.42, 0.08, 0.08, 0.08, 0.08, 0.06, 0.05, 0.05, 0.05, 0.05)
  ),
  Registration_Date = random_dates(n_patients),
  Blood_Group = pick(
    c("A+", "A-", "B+", "B-", "AB+", "AB-", "O+", "O-"),
    n_patients
  ),
  Patient_Type = pick(
    c("Inpatient", "Outpatient", "Emergency"),
    n_patients,
    prob = c(0.25, 0.60, 0.15)
  )
)


# ============================================================
# 3. DOCTORS DATASET
# ============================================================

specialty_names <- c(
  "Cardiology",
  "Neurology",
  "Internal Medicine",
  "General Surgery",
  "Orthopedics",
  "Pediatrics",
  "Gynecology",
  "Dermatology",
  "Otolaryngology",
  "Emergency Medicine"
)

doctor_rows <- list()
next_doctor_id <- 2001

for (i in seq_along(department_names)) {

  current_department <- department_names[i]
  number_of_doctors <- sample(3:6, size = 1)

  doctor_rows[[i]] <- data.frame(
    Doctor_ID = next_doctor_id:
      (next_doctor_id + number_of_doctors - 1),
    Doctor_Name = make_names(number_of_doctors),
    Specialization = rep(specialty_names[i], number_of_doctors),
    Department = rep(current_department, number_of_doctors),
    Experience = sample(
      2:30,
      size = number_of_doctors,
      replace = TRUE
    ),
    Appointment_Count = rep(0, number_of_doctors)
  )

  next_doctor_id <- next_doctor_id + number_of_doctors
}

Doctors <- do.call(rbind, doctor_rows)
rownames(Doctors) <- NULL


# ============================================================
# 4. DEPARTMENTS DATASET
# ============================================================

Departments <- data.frame(
  Department_ID = 1:length(department_names),
  Department_Name = department_names,
  Doctor_ID = sapply(department_names, function(dept) {
    min(Doctors$Doctor_ID[Doctors$Department == dept])
  }),
  Total_Doctors = sapply(department_names, function(dept) {
    sum(Doctors$Department == dept)
  }),
  Total_Nurses = sample(
    8:25,
    size = length(department_names),
    replace = TRUE
  ),
  Total_Patients = rep(0, length(department_names))
)

rownames(Departments) <- NULL


# ============================================================
# 5. ADMISSIONS DATASET
# ============================================================

n_admissions <- 360

admission_dates <- random_dates(n_admissions)

length_of_stay <- pick(
  c(1, 2, 3, 4, 5, 7, 10, 14),
  n_admissions,
  prob = c(0.12, 0.18, 0.20, 0.16, 0.13, 0.10, 0.07, 0.04)
)

diagnoses <- c(
  "Hypertension", "Diabetes", "Pneumonia", "Fracture",
  "Migraine", "Heart Disease", "Appendicitis", "Asthma",
  "Gastroenteritis", "Infection", "Maternity Care"
)

treatment_types <- c(
  "Medication", "Surgery", "Observation",
  "Physiotherapy", "Emergency Care", "Routine Treatment"
)

Admissions <- data.frame(
  Admission_ID = 3001:(3000 + n_admissions),
  Patient_ID = pick(Patients$Patient_ID, n_admissions),
  Admission_Date = admission_dates,
  Discharge_Date = admission_dates + length_of_stay,
  Admission_Type = pick(
    c("Emergency", "Planned"),
    n_admissions,
    prob = c(0.45, 0.55)
  ),
  Admission_Status = pick(
    c("Admitted", "Discharged"),
    n_admissions,
    prob = c(0.12, 0.88)
  ),
  Discharge_Status = pick(
    c("Discharged", "Transferred", "Other"),
    n_admissions,
    prob = c(0.91, 0.06, 0.03)
  ),
  Diagnosis = pick(diagnoses, n_admissions),
  Treatment_Type = pick(treatment_types, n_admissions),
  Length_of_Stay = length_of_stay,
  Readmission = sample(
    c(TRUE, FALSE),
    n_admissions,
    replace = TRUE,
    prob = c(0.12, 0.88)
  )
)


# ============================================================
# 6. APPOINTMENTS DATASET
# ============================================================

n_appointments <- 950

appointment_departments <- pick(
  department_names,
  n_appointments
)

appointment_doctor_ids <- sapply(
  appointment_departments,
  function(dept) {
    pick(
      Doctors$Doctor_ID[Doctors$Department == dept],
      1
    )
  }
)

Appointments <- data.frame(
  Appointment_ID = 4001:(4000 + n_appointments),
  Patient_ID = pick(Patients$Patient_ID, n_appointments),
  Doctor_ID = as.integer(appointment_doctor_ids),
  Department = appointment_departments,
  Appointment_Date = random_dates(n_appointments),
  Appointment_Time = sprintf(
    "%02d:%02d",
    sample(8:18, n_appointments, replace = TRUE),
    pick(c(0, 15, 30, 45), n_appointments)
  ),
  Appointment_Type = pick(
    c("New", "Follow-up"),
    n_appointments
  ),
  Appointment_Status = pick(
    c("Completed", "Cancelled", "Missed"),
    n_appointments,
    prob = c(0.78, 0.12, 0.10)
  ),
  Waiting_Time = pmin(
    pmax(round(rnorm(n_appointments, mean = 32, sd = 18)), 3),
    120
  )
)

# Calculate appointment counts for each doctor.
Doctors$Appointment_Count <- sapply(
  Doctors$Doctor_ID,
  function(id) {
    sum(Appointments$Doctor_ID == id)
  }
)

# Calculate unique patients seen by each department.
Departments$Total_Patients <- sapply(
  Departments$Department_Name,
  function(dept) {
    length(unique(
      Appointments$Patient_ID[Appointments$Department == dept]
    ))
  }
)


# ============================================================
# 7. FINANCIAL DATASET
# ============================================================

n_transactions <- 700

consultation_fee <- pick(
  c(800, 1000, 1200, 1500, 1800, 2000),
  n_transactions
)

treatment_cost <- pick(
  c(0, 1500, 3000, 5000, 8000, 12000, 20000),
  n_transactions
)

medication_cost <- pick(
  c(300, 500, 800, 1200, 2000, 3500),
  n_transactions
)

laboratory_cost <- pick(
  c(0, 500, 1000, 1500, 2500, 4000),
  n_transactions
)

total_bill <- consultation_fee +
  treatment_cost +
  medication_cost +
  laboratory_cost

payment_status <- pick(
  c("Paid", "Pending", "Partial"),
  n_transactions,
  prob = c(0.76, 0.12, 0.12)
)

amount_paid <- ifelse(
  payment_status == "Paid",
  total_bill,
  ifelse(
    payment_status == "Pending",
    0,
    round(total_bill * runif(n_transactions, 0.25, 0.80))
  )
)

Financial <- data.frame(
  Transaction_ID = 5001:(5000 + n_transactions),
  Transaction_Date = random_dates(n_transactions),
  Patient_ID = pick(Patients$Patient_ID, n_transactions),
  Department = pick(department_names, n_transactions),
  Consultation_Fee = consultation_fee,
  Treatment_Cost = treatment_cost,
  Medication_Cost = medication_cost,
  Laboratory_Cost = laboratory_cost,
  Total_Bill = total_bill,
  Amount_Paid = amount_paid,
  Payment_Status = payment_status
)


# ============================================================
# 8. EMPLOYEES / HOSPITAL STAFF DATASET
# ============================================================

n_employees <- 120

employee_type <- pick(
  c("Doctor", "Nurse", "Technician", "Administrative"),
  n_employees,
  prob = c(0.15, 0.40, 0.25, 0.20)
)

employee_salary <- ifelse(
  employee_type == "Doctor",
  round(runif(n_employees, 100000, 350000)),
  ifelse(
    employee_type == "Nurse",
    round(runif(n_employees, 45000, 120000)),
    ifelse(
      employee_type == "Technician",
      round(runif(n_employees, 40000, 100000)),
      round(runif(n_employees, 35000, 150000))
    )
  )
)

Employees <- data.frame(
  Employee_ID = 6001:(6000 + n_employees),
  Employee_Name = make_names(n_employees),
  Employee_Type = employee_type,
  Department = pick(department_names, n_employees),
  Designation = pick(
    c("Junior", "Senior", "Supervisor", "Manager"),
    n_employees
  ),
  Joining_Date = random_dates(n_employees),
  Salary = employee_salary,
  Attendance = round(runif(n_employees, 75, 100), 1),
  Employment_Status = pick(
    c("Active", "Resigned", "On Leave"),
    n_employees,
    prob = c(0.90, 0.06, 0.04)
  )
)

# Create a Staff version as well, for dashboard code that refers to Staff.
# These columns use the same names as the earlier hospital staff table.
Staff <- data.frame(
  Staff_ID = Employees$Employee_ID,
  Staff_Name = Employees$Employee_Name,
  Staff_Role = Employees$Employee_Type,
  Department = Employees$Department,
  Designation = Employees$Designation,
  Salary = Employees$Salary,
  Joining_Date = Employees$Joining_Date,
  Attendance_Percentage = Employees$Attendance,
  Employment_Status = Employees$Employment_Status
)


# ============================================================
# 9. BEDS DATASET
# ============================================================

bed_rows <- list()
next_bed_id <- 1

for (dept in department_names) {

  number_of_beds <- sample(18:35, size = 1)

  bed_rows[[dept]] <- data.frame(
    Bed_ID = next_bed_id:
      (next_bed_id + number_of_beds - 1),
    Ward_Name = paste(
      dept,
      "Ward",
      sample(1:3, number_of_beds, replace = TRUE)
    ),
    Department = rep(dept, number_of_beds),
    Bed_Type = pick(
      c("General", "Private", "ICU"),
      number_of_beds,
      prob = c(0.72, 0.20, 0.08)
    ),
    Bed_Status = pick(
      c("Occupied", "Vacant", "Maintenance"),
      number_of_beds,
      prob = c(0.68, 0.28, 0.04)
    )
  )

  next_bed_id <- next_bed_id + number_of_beds
}

Beds <- do.call(rbind, bed_rows)
rownames(Beds) <- NULL

# Add department-level capacity totals to each bed record.
bed_summary <- aggregate(
  Bed_ID ~ Department,
  data = Beds,
  FUN = length
)
names(bed_summary)[2] <- "Total_Beds"

occupied_summary <- aggregate(
  I(Bed_Status == "Occupied") ~ Department,
  data = Beds,
  FUN = sum
)
names(occupied_summary)[2] <- "Occupied_Beds"

available_summary <- aggregate(
  I(Bed_Status == "Vacant") ~ Department,
  data = Beds,
  FUN = sum
)
names(available_summary)[2] <- "Available_Beds"

bed_summary <- merge(bed_summary, occupied_summary, by = "Department")
bed_summary <- merge(bed_summary, available_summary, by = "Department")

Beds <- merge(Beds, bed_summary, by = "Department", all.x = TRUE)
Beds <- Beds[order(Beds$Bed_ID), ]


# ------------------------------------------------------------
# OPTIONAL TIME-SERIES DATA FOR ANIMATED BED OCCUPANCY GRAPHS
# ------------------------------------------------------------
# This creates a monthly snapshot for every bed.
# Use Snapshot_Date as the time variable when building animations.

snapshot_dates <- seq(
  as.Date("2025-01-01"),
  as.Date("2026-12-01"),
  by = "month"
)

Bed_Status_History <- expand.grid(
  Bed_ID = Beds$Bed_ID,
  Snapshot_Date = snapshot_dates
)

Bed_Status_History <- merge(
  Bed_Status_History,
  Beds[, c("Bed_ID", "Ward_Name", "Department", "Bed_Type")],
  by = "Bed_ID",
  all.x = TRUE
)

Bed_Status_History$Bed_Status <- pick(
  c("Occupied", "Vacant", "Maintenance"),
  nrow(Bed_Status_History),
  prob = c(0.68, 0.28, 0.04)
)

# Monthly capacity totals for each department.
history_key <- interaction(
  Bed_Status_History$Snapshot_Date,
  Bed_Status_History$Department,
  drop = TRUE
)

history_summary <- do.call(
  rbind,
  lapply(split(Bed_Status_History, history_key), function(x) {
    data.frame(
      Snapshot_Date = x$Snapshot_Date[1],
      Department = x$Department[1],
      Total_Beds = nrow(x),
      Occupied_Beds = sum(x$Bed_Status == "Occupied"),
      Available_Beds = sum(x$Bed_Status == "Vacant"),
      Maintenance_Beds = sum(x$Bed_Status == "Maintenance")
    )
  })
)

Bed_Status_History <- merge(
  Bed_Status_History,
  history_summary,
  by = c("Snapshot_Date", "Department"),
  all.x = TRUE
)

Bed_Status_History <- Bed_Status_History[
  order(Bed_Status_History$Snapshot_Date, Bed_Status_History$Bed_ID),
]


# ============================================================
# 10. CHECK THE GENERATED DATASETS
# ============================================================

# These data frames are now available in your R Environment:
#
# Patients
# Admissions
# Departments
# Doctors
# Appointments
# Financial
# Employees
# Beds

dataset_summary <- data.frame(
  Dataset = c(
    "Patients",
    "Admissions",
    "Departments",
    "Doctors",
    "Appointments",
    "Financial",
    "Employees",
    "Staff",
    "Beds",
    "Bed_Status_History"
  ),
  Number_of_Records = c(
    nrow(Patients),
    nrow(Admissions),
    nrow(Departments),
    nrow(Doctors),
    nrow(Appointments),
    nrow(Financial),
    nrow(Employees),
    nrow(Staff),
    nrow(Beds),
    nrow(Bed_Status_History)
  )
)

print(dataset_summary)


# ============================================================
# 11. OPTIONAL: INSPECT DATA
# ============================================================

# Run these separately in the Console when you want to inspect
# a dataset:
#
# View(Patients)
# View(Admissions)
# View(Departments)
# View(Doctors)
# View(Appointments)
# View(Financial)
# View(Employees)
# View(Staff)
# View(Beds)
#
# To see the variable names:
# names(Patients)
# names(Admissions)
# names(Departments)
# names(Doctors)
# names(Appointments)
# names(Financial)
# names(Employees)
# names(Staff)
# names(Beds)


# ============================================================
# 12. OPTIONAL: SAVE DATASETS AS CSV FILES
# ============================================================

# The data already exist as R data frames.
# You do NOT need CSV files to use them in an R Shiny dashboard.
#
# Uncomment the following lines only if you also want CSV copies:
#
# write.csv(Patients, "Patients.csv", row.names = FALSE)
# write.csv(Admissions, "Admissions.csv", row.names = FALSE)
# write.csv(Departments, "Departments.csv", row.names = FALSE)
# write.csv(Doctors, "Doctors.csv", row.names = FALSE)
# write.csv(Appointments, "Appointments.csv", row.names = FALSE)
# write.csv(Financial, "Financial.csv", row.names = FALSE)
# write.csv(Employees, "Employees.csv", row.names = FALSE)
# write.csv(Staff, "Staff.csv", row.names = FALSE)
# write.csv(Beds, "Beds.csv", row.names = FALSE)
# write.csv(Bed_Status_History, "Bed_Status_History.csv", row.names = FALSE)

# ============================================================
# END OF SYNTHETIC DATA 
# No dashboard, UI, plots, or animations are created here.
# ============================================================


# =====================================================================
# SHALAMAR HOSPITAL - ANALYTICS PAGES FOR A 8-PAGE SHINY PROJECT
# =====================================================================

# PURPOSE:
# This file creates the GRAPHICAL / ANALYTICAL PART of the dashboard.
# It does NOT regenerate the synthetic data.
# Includes the analytical pages, whole-dashboard summary, YouTube page and biography page.
#

# GRAPH TYPES USED:
#   - KPI cards
#   - Normal line graphs
#   - Histograms
#   - Boxplots
#   - Scatter plots
#   - Animated line / point graphs using Plotly
#

# The dashboard contains 8  pages:
# 1. Hospital Overview
# 2. Patient Analytics
# 3. Hospital Operations
# 4. Financial Analytics
# 5. Appointments & Services
# 6. Dashboard Summary
# 7. YouTube Video
# 8. Personal Biography
# =====================================================================



# ---------------------------------------------------------------------
# Key Terms of the R Shiny Dashboard
# ---------------------------------------------------------------------
# dashboardPage(): creates the overall dashboard structure.
# dashboardHeader(): creates the title strip at the top.
# dashboardSidebar(): creates the left-hand navigation/filter area.
# sidebarMenu() and menuItem(): create clickable page navigation.
# dashboardBody(): holds the content that appears when a page is selected.
# tabItems(): groups all dashboard pages; tabItem() defines one page.
# fluidRow(): places components side by side in a responsive row.
# box(): creates a titled panel around a graph or table.
# valueBoxOutput(): reserves a space for a KPI card made by the server.
# plotOutput(), plotlyOutput(), DTOutput(): reserve spaces for graphs
# and tables; the server fills these spaces using the same output IDs.
# server(): contains the calculations and instructions that create outputs.
# reactive(): recalculates filtered data when an input changes.
# renderValueBox(), renderPlot(), renderPlotly(), renderDT(), renderUI():
# create the matching KPI, static graph, interactive graph, table or UI.
# input$... reads a control selected by the user in the sidebar/page.
# output$... sends a result from the server to the matching UI output ID.
# %>% is the pipe: it passes the result on its left into the next step.
# mutate() adds/changes columns; filter() keeps matching rows;
# group_by() creates groups; summarise() calculates group summaries;
# count() counts rows; arrange() sorts rows; left_join() combines tables.
#

# ---------------------------------------------------------------------
# 1. INSTALL AND LOAD THE REQUIRED PACKAGES
# ---------------------------------------------------------------------

# These packages are needed for the Shiny layout, graphs and tables.
required_packages <- c(                                             # Store several values together in a vector.
  "shiny",
  "shinydashboard",
  "dplyr",
  "tidyr",
  "ggplot2",
  "plotly",
  "DT"
)


#Load the packages into the current R session.
library(shiny)                                                      # Load this package so its functions are available.
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)

# Embedded profile photograph (kept inside this R script; no separate upload is needed).
# This is encoded image data, not ordinary R commands. It is passed to the
# biography page later so the profile photo appears without an upload button.
profile_photo_base64 <- paste0(                                     # Join text pieces together without adding spaces automatically.
  c(                                                                # Combine the listed values into one vector.
    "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",
    "GJtbB/6cIwSlbU4j1AA="
  ),
  collapse = ""
)



# ---------------------------------------------------------------------
# 2. CHECK THAT THE SYNTHETIC DATASETS HAVE BEEN GENERATED
# ---------------------------------------------------------------------

# The dashboard uses data frames created by the separate data generator.
# Older dashboard pages may call the employee table "Staff", while the
# newer generator calls it "Employees". Create a compatible Staff table
# automatically when only Employees is present.
if (!exists("Staff", envir = .GlobalEnv) &&                         # exists() checks whether an object with this name is available.
    exists("Employees", envir = .GlobalEnv)) {

  Staff <- data.frame(                                              # Build a data frame from the listed columns.
    Staff_ID = Employees$Employee_ID,
    Staff_Name = Employees$Employee_Name,
    Staff_Role = Employees$Employee_Type,
    Department = Employees$Department,
    Designation = Employees$Designation,
    Salary = Employees$Salary,
    Joining_Date = Employees$Joining_Date,
    Attendance_Percentage = Employees$Attendance,
    Employment_Status = Employees$Employment_Status
  )

  assign("Staff", Staff, envir = .GlobalEnv)                        # assign() creates an object with the specified name in the chosen environment.
}

required_data <- c(
  "Patients",
  "Admissions",
  "Departments",
  "Doctors",
  "Appointments",
  "Financial",
  "Employees",
  "Staff",
  "Beds",
  "Bed_Status_History"
)

# Check which required data frames are missing from the Environment.
missing_data <- required_data[
  !vapply(required_data, exists, logical(1), envir = .GlobalEnv)
]

# Stop with a helpful message if the data generator has not been run.
if (length(missing_data) > 0) {
  stop(                                                             # Stop the script and show the user this error message.
    paste(                                                          # Join text pieces together with spaces.
      "First run the Synthetic Data Generator. Missing data frames:",
      paste(missing_data, collapse = ", ")
    )
  )
}


# ---------------------------------------------------------------------
# 3. HELPER FUNCTIONS
# ---------------------------------------------------------------------

# This function safely calculates a mean.
# It returns zero when the selected data have no rows.
safe_mean <- function(x) {                                          # Define a reusable function so the same calculation can be called again.
  if (length(x) == 0 || all(is.na(x))) {
    return(0)                                                       # Send this result back from the function immediately.
  }

  mean(x, na.rm = TRUE)                                             # Calculate the average; na.rm = TRUE skips missing values.
}

# This function displays large numbers with commas.
format_number <- function(x, digits = 0) {
  format(                                                           # Format the date or number for display.
    round(x, digits),                                               # Round the number to the requested number of decimal places.
    big.mark = ",",
    scientific = FALSE,
    trim = TRUE,
    nsmall = digits
  )
}

# This function converts a date into the first day of its month.
# It makes monthly grouping easier for time-series graphs.
month_start <- function(x) {
  as.Date(format(as.Date(x), "%Y-%m-01"))                           # Convert the value into a date.
}

# Keep department names available for the dashboard filter.
department_choices <- sort(unique(as.character(Departments$Department_Name))) # Sort the values into ascending order.

# Use the actual data date limits for the date-range control.
all_dashboard_dates <- c(
  Patients$Registration_Date,
  Appointments$Appointment_Date,
  Admissions$Admission_Date,
  Financial$Transaction_Date
)

dashboard_min_date <- min(all_dashboard_dates, na.rm = TRUE)        # Find the smallest value, here used to identify the earliest date.
dashboard_max_date <- max(all_dashboard_dates, na.rm = TRUE)        # Find the largest value, here used to identify the latest date.


# ---------------------------------------------------------------------
# 4. USER INTERFACE: SIDEBAR AND ANALYTICS PAGES
# ---------------------------------------------------------------------

# dashboardPage() combines the header, sidebar and body into one dashboard.
ui <- dashboardPage(

  # Dashboard header shown at the top of every page.
  dashboardHeader(                                                  # Create the title strip at the top of the dashboard.
    title = "Shalamar Hospital Analytics",
    titleWidth = 300
  ),

  # Sidebar contains page navigation and filters.
  dashboardSidebar(                                                 # Create the left sidebar containing navigation and filters.
    width = 280,                                                    # Set how much horizontal space this component occupies.

    # sidebarMenu() contains the clickable navigation items. Each menuItem()
    # tabName must match the tabName of its corresponding tabItem() below.
    sidebarMenu(                                                    # Group the clickable page-navigation items.
      # Page 1: institutional overview and overall hospital trends.
      menuItem(                                                     # menuItem() creates one clickable sidebar link; tabName connects it to the matching tabItem().
        "Hospital Overview",
        tabName = "overview",
        icon = icon("dashboard")                                    # icon() selects the small symbol shown beside a KPI or heading.
      ),

      # Page 2: patient demographics and patient-related measures.
      menuItem(
        "Patient Analytics",
        tabName = "patients",
        icon = icon("users")
      ),

      # Page 3: hospital operations, finance and capacity.
      menuItem(
        "Hospital Operations",
        tabName = "operations",
        icon = icon("hospital")
      ),
      menuItem("Financial Analytics", tabName = "financial", icon = icon("money-bill-wave")),
      menuItem("Appointments & Services", tabName = "appointments", icon = icon("calendar-check")),
      menuItem("Dashboard Summary", tabName = "summary", icon = icon("clipboard-list")),
      menuItem(
        "YouTube Video",
        tabName = "video",
        icon = icon("youtube-play")
      ),
      menuItem(
        "My Biography",
        tabName = "biography",
        icon = icon("user")
      )
    ),

    hr(),

    # This filter controls the reporting period for date-based data.
    dateRangeInput(                                                 # Create a date selector with a start and end date.
      inputId = "date_range",
      label = "Select reporting period",
      start = dashboard_min_date,
      end = dashboard_max_date,
      min = dashboard_min_date,
      max = dashboard_max_date
    ),

    # This filter allows the user to focus on one hospital department.
    selectInput(                                                    # selectInput() creates a dropdown where the user chooses a value.
      inputId = "department_filter",
      label = "Select department",
      choices = c("All Departments", department_choices),
      selected = "All Departments"
    ),

    # This filter is used on the patient analytics page.
    selectInput(
      inputId = "gender_filter",
      label = "Select patient gender",
      choices = c("All", "Female", "Male"),
      selected = "All"
    ),

    # Clearly label the data as fictional.
    helpText(
      "Demonstration dashboard. All records are synthetic, not real hospital records."
    )
  ),

  # dashboardBody contains the content of each page.
  dashboardBody(                                                    # Hold the page content displayed on the right side.

    # A small style adjustment for a cleaner dashboard appearance.
    tags$head(                                                      # tags$ functions create HTML elements such as headings, paragraphs, links and images.
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f6f9;
        }
        .box {
          border-radius: 6px;
        }
        .small-box {
          border-radius: 6px;
        }
        /* Give every KPI card on the Overview and Summary pages identical dimensions. */
        #kpi_patients .small-box,
        #kpi_appointments .small-box,
        #kpi_admissions .small-box,
        #kpi_revenue .small-box,
        #summary_patients .small-box,
        #summary_appointments .small-box,
        #summary_admissions .small-box,
        #summary_staff .small-box,
        #summary_revenue .small-box,
        #summary_completion .small-box,
        #summary_wait .small-box,
        #summary_occupancy .small-box {
          width: 100%;
          height: 120px;
          min-height: 120px;
          box-sizing: border-box;
        }
        /* Keep the revenue figures on one line and fit them inside their cards. */
        #kpi_revenue .small-box h3,
        #summary_revenue .small-box h3 {
          white-space: nowrap;
          font-size: clamp(14px, 1.25vw, 22px);
        }
      "))
    ),

    # tabItems() is the container for all pages. Each tabItem() below is one
    # page; its tabName matches the matching menuItem() in the sidebar.
    tabItems(                                                       # Group all dashboard pages in one navigation container.

      # ===============================================================
      # PAGE 1: HOSPITAL OVERVIEW
      # ===============================================================

      tabItem(                                                      # Define the content for one page selected from the sidebar.
        tabName = "overview",

        h2("Hospital Overview"),

        # KPI cards provide quick summaries before the graphs.
        # fluidRow() places the four KPI cards in one row. Each width of 3
        # uses one quarter of the 12-column Bootstrap layout.
        # valueBoxOutput() is a placeholder; the server creates each card.
        fluidRow(                                                   # fluidRow() arranges components across a responsive 12-column row.
          valueBoxOutput("kpi_patients", width = 3),                # valueBoxOutput() reserves a place for a KPI card created in the server.
          valueBoxOutput("kpi_appointments", width = 3),
          valueBoxOutput("kpi_admissions", width = 3),
          valueBoxOutput("kpi_revenue", width = 3)
        ),

        # Normal line graph: patient registrations by month.
        # box() creates a titled panel; plotOutput() reserves space for a
        # normal ggplot graph that is created in the server section.
        fluidRow(
          box(                                                      # box() places a graph or table inside a titled panel.
            title = "Monthly Patient Registrations",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("registration_line", height = 300)           # plotOutput() reserves a place for a regular graph created in the server.
          ),

          # Normal histogram: distribution of patient ages.
          box(
            title = "Patient Age Distribution",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("age_histogram_overview", height = 300)
          )
        ),

        # Animated graph: department visits accumulate month by month.
        fluidRow(
          box(
            title = "Animated Monthly Patient Visits by Department",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            # plotlyOutput() reserves space for the interactive Plotly graph.
            plotlyOutput("animated_visits", height = 430),          # plotlyOutput() reserves a place for an interactive Plotly graph.
            sliderInput(                                            # Create a slider used to select the animation month.
              inputId = "visit_month_index",
              label = "Animate monthly visits",
              min = 1,
              max = 1,
              value = 1,
              step = 1,
              animate = animationOptions(interval = 1000, loop = FALSE)
            )
          )
        ),

        # The summary table is placed after the overview graphs.
        fluidRow(
          box(
            title = "Hospital Overview Summary",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            # DTOutput() reserves space for an interactive data table.
            DTOutput("overview_summary_table")                      # DTOutput() reserves a place for an interactive data table.
          )
        )
      ),


      # ===============================================================
      # PAGE 2: PATIENT ANALYTICS
      # This page uses the same tabItem/fluidRow/box pattern explained above.
      # ===============================================================

      tabItem(
        tabName = "patients",

        h2("Patient Analytics"),

        # Patient-related KPI cards.
        fluidRow(
          valueBoxOutput("kpi_patient_total", width = 4),
          valueBoxOutput("kpi_average_age", width = 4),
          valueBoxOutput("kpi_female_share", width = 4)
        ),

        # Histogram and boxplot show distributions rather than category bars.
        fluidRow(
          box(
            title = "Distribution of Patient Ages",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("patient_age_histogram", height = 320)
          ),

          box(
            title = "Patient Age by Gender",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("age_gender_boxplot", height = 320)
          )
        ),

        # Scatter graph explores the relationship between age and waiting time.
        fluidRow(
          box(
            title = "Patient Age vs Appointment Waiting Time",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotOutput("age_wait_scatter", height = 340)
          )
        ),

        # Patient records are shown in a searchable and sortable table.
        fluidRow(
          box(
            title = "Patient Records",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("patient_data_table")
          )
        ),

        # Summary table is placed at the end of this page's graphs and records.
        fluidRow(
          box(
            title = "Patient Summary by Gender",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            DTOutput("patient_summary_table")
          )
        )
      ),


      # ===============================================================
      # PAGE 3: HOSPITAL OPERATIONS
      # Only the page title, KPI IDs, graph IDs and table IDs differ here.
      # ===============================================================

      tabItem(
        tabName = "operations",

        h2("Hospital Operations & Performance"),

        # Operational KPI cards.
        fluidRow(
          valueBoxOutput("kpi_average_stay", width = 3),
          valueBoxOutput("kpi_completion_rate", width = 3),
          valueBoxOutput("kpi_waiting_time", width = 3),
          valueBoxOutput("kpi_bed_occupancy", width = 3)
        ),

        # Normal line graph: revenue collected each month.
        fluidRow(
          box(
            title = "Monthly Revenue Collected",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("monthly_revenue_line", height = 320)
          ),

          # Normal boxplot: compares waiting-time distributions by department.
          box(
            title = "Appointment Waiting Time by Department",
            status = "primary",
            solidHeader = TRUE,
            width = 6,
            plotOutput("waiting_time_boxplot", height = 320)
          )
        ),

        # Animated graph: bed occupancy changes across monthly snapshots.
        fluidRow(
          box(
            title = "Animated Monthly Bed Occupancy",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("animated_bed_occupancy", height = 500)
          )
        ),

        # Detailed operational records.
        fluidRow(
          box(
            title = "Appointment Records",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("appointment_data_table")
          )
        ),

        fluidRow(
          box(
            title = "Financial Transaction Records",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            DTOutput("financial_data_table")
          )
        ),

        # This is the final summary table, after all graphs and data tables.
        fluidRow(
          box(
            title = "Hospital Management Summary by Department",
            status = "success",
            solidHeader = TRUE,
            width = 12,
            DTOutput("management_summary_table")
          )
        )
      ),

      # ===============================================================
      # PAGE 4: FINANCIAL ANALYTICS
      # Reuses the same page layout pattern, with financial outputs.
      # ===============================================================
      tabItem(
        tabName = "financial",
        h2("Financial Analytics"),
        fluidRow(
          valueBoxOutput("fin_total_billed", width = 4),
          valueBoxOutput("fin_total_collected", width = 4),
          valueBoxOutput("fin_outstanding", width = 4)
        ),
        fluidRow(
          box(title = "Monthly Revenue Trend", status = "primary", solidHeader = TRUE,
              width = 8, plotOutput("financial_monthly_line", height = 330)),
          box(title = "Transaction Amount Distribution", status = "primary", solidHeader = TRUE,
              width = 4, plotOutput("financial_amount_hist", height = 330))
        ),
        fluidRow(
          box(title = "Financial Transactions", status = "primary", solidHeader = TRUE,
              width = 12, DTOutput("financial_page_table"))
        )
      ),

      # ===============================================================
      # PAGE 5: APPOINTMENTS AND SERVICES
      # Reuses the same page layout pattern, with appointment outputs.
      # ===============================================================
      tabItem(
        tabName = "appointments",
        h2("Appointments & Services"),
        fluidRow(
          valueBoxOutput("appt_total_kpi", width = 4),
          valueBoxOutput("appt_completed_kpi", width = 4),
          valueBoxOutput("appt_wait_kpi", width = 4)
        ),
        fluidRow(
          box(title = "Monthly Appointment Trend", status = "primary", solidHeader = TRUE,
              width = 6, plotOutput("appointment_monthly_line", height = 320)),
          box(title = "Waiting Time Distribution", status = "primary", solidHeader = TRUE,
              width = 6, plotOutput("appointment_wait_hist", height = 320))
        ),
        fluidRow(
          box(title = "Animated Appointment Activity by Department", status = "primary", solidHeader = TRUE,
              width = 12, plotlyOutput("animated_appointment_activity", height = 400),
              sliderInput("appointment_month_index", "Play through months", min = 1, max = 1,
                          value = 1, step = 1,
                          animate = animationOptions(interval = 900, loop = FALSE)))
        ),
        fluidRow(
          box(title = "Appointment Records", status = "primary", solidHeader = TRUE,
              width = 12, DTOutput("appointments_page_table"))
        )
      ),

      # ===============================================================
      # PAGE 6: WHOLE-DASHBOARD KPI SUMMARY
      # Reuses the same KPI and table components to summarise all pages.
      # ===============================================================
      tabItem(
        tabName = "summary",
        h2("Complete Hospital Dashboard Summary"),
        p("A consolidated snapshot of the key measures shown across the analytical pages. All figures respond to the selected date and department filters."),
        fluidRow(
          valueBoxOutput("summary_patients", width = 3),
          valueBoxOutput("summary_appointments", width = 3),
          valueBoxOutput("summary_admissions", width = 3),
          valueBoxOutput("summary_staff", width = 3)
        ),
        fluidRow(
          valueBoxOutput("summary_revenue", width = 3),
          valueBoxOutput("summary_completion", width = 3),
          valueBoxOutput("summary_wait", width = 3),
          valueBoxOutput("summary_occupancy", width = 3)
        ),
        fluidRow(
          box(title = "Dashboard-Wide KPI Summary", status = "success", solidHeader = TRUE,
              width = 12, DTOutput("whole_dashboard_summary_table"))
        )
      ),

      # ===============================================================
      # PAGE 7: YOUTUBE VIDEO
      # The fixed YouTube embed displays the complete video on this page.
      # ===============================================================
      tabItem(
        tabName = "video",
        h2("Explanation Video"),
        tags$div(
          style = "width: 100%; max-width: 1100px; margin: 20px auto;",
          tags$iframe(
            src = "https://www.youtube-nocookie.com/embed/BDqkufKuSOQ",
            width = "100%",
            height = "620",
            frameborder = "0",
            allow = "accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture; web-share",
            allowfullscreen = NA
          )
        )
      ),

      # ===============================================================
      # PAGE 8: PERSONAL BIOGRAPHY
      # tags$ functions build HTML elements such as headings, paragraphs
      # and images. The photograph is embedded above in base64 format.
      # ===============================================================
      tabItem(
        tabName = "biography",
        h2("About Me"),
        p("A short professional profile and introduction."),
        fluidRow(
          box(
            title = "Profile",
            status = "primary",
            solidHeader = TRUE,
            width = 4,
            tags$div(
              style = "padding: 10px; text-align: center;",
              tags$img(
                src = paste0("data:image/webp;base64,", profile_photo_base64),
                alt = "Profile photograph of Zahra Hussain",
                style = paste(
                  "display: block; width: 100%; height: 320px;",
                  "object-fit: cover; object-position: center 28%;",
                  "border-radius: 12px; margin: 0 auto 14px auto;",
                  "box-shadow: 0 4px 14px rgba(0,0,0,0.12);"
                )
              ),
              tags$h3("Zahra Hussain", style = "margin-top: 8px;"),
              tags$p(
                "BS Statistics with Data Science",
                style = "color: #167D9A; font-weight: 600; margin-bottom: 4px;"
              ),
              tags$p("Fourth Semester", style = "color: #667085;")
            )
          ),
          box(
            title = "Biography",
            status = "success",
            solidHeader = TRUE,
            width = 8,
            uiOutput("biography_profile")
          )
        )
      )
    )
  )
)


# ---------------------------------------------------------------------
# 5. SERVER: FILTER THE DATA ACCORDING TO USER SELECTIONS
# ---------------------------------------------------------------------

# server() connects the UI controls to filtered data and page outputs.
# The output IDs below must match the IDs used in the UI section above.
server <- function(input, output, session) {

  # Read the selected start and end dates from the sidebar.
  # reactive() reruns this calculation whenever the date-range input changes.
  selected_dates <- reactive({
    req(input$date_range)

    list(
      start = as.Date(input$date_range[1]),
      end = as.Date(input$date_range[2])
    )
  })

  # Filter patients according to registration date.
  # The gender filter is also applied on the patient analytics page.
  # The following reactive data objects are filtered versions of the source
  # data. All graphs and KPIs use these objects so filters stay consistent.
  patient_data <- reactive({
    dates <- selected_dates()                                           # Save the selected start and end dates for this filter.

    # Exclude age zero: the synthetic data represents living patients in years,
    # so the minimum displayed age should be at least one year.
    male_first_names <- c("Ali", "Ahmed", "Usman", "Hamza", "Bilal", "Hassan", "Abdullah", "Ibrahim", "Saad") # List the first names mapped to Male in this synthetic data.
    female_first_names <- c("Ayesha", "Fatima", "Zainab", "Maryam", "Hania", "Sara", "Mahnoor", "Hira", "Maham", "Dua") # List the first names mapped to Female in this synthetic data.

    data <- Patients %>%                                                # Start with patient records, then apply the date and age filters.
      filter(
        Registration_Date >= dates$start,
        Registration_Date <= dates$end,
        Age >= 1
      ) %>%
      mutate(
        First_Name = sub(" .*", "", as.character(Patient_Name)),        # Extract the first word of each patient name for the synthetic gender consistency check.
        Gender = case_when(                                             # Set gender from the first name when it is in one of the known name lists.
          First_Name %in% male_first_names ~ "Male",
          First_Name %in% female_first_names ~ "Female",
          TRUE ~ as.character(Gender)
        )
      )

    if (input$gender_filter != "All") {
      data <- data %>% filter(Gender == input$gender_filter)            # Apply the gender dropdown only when the user selects Male or Female.
    }

    data
  })

  # Filter admissions using the admission date.
  admission_data <- reactive({
    dates <- selected_dates()

    Admissions %>%
      filter(
        Admission_Date >= dates$start,
        Admission_Date <= dates$end
      )
  })

  # Filter appointments using date and selected department.
  appointment_data <- reactive({
    dates <- selected_dates()

    data <- Appointments %>%
      filter(
        Appointment_Date >= dates$start,
        Appointment_Date <= dates$end
      )

    if (input$department_filter != "All Departments") {
      data <- data %>%
        filter(Department == input$department_filter)
    }

    data
  })

  # Filter financial transactions using transaction date and department.
  financial_data <- reactive({
    dates <- selected_dates()

    data <- Financial %>%
      filter(
        Transaction_Date >= dates$start,
        Transaction_Date <= dates$end
      )

    if (input$department_filter != "All Departments") {
      data <- data %>%
        filter(Department == input$department_filter)
    }

    data
  })

  # Filter bed-status history using the selected monthly snapshot dates.
  bed_history_data <- reactive({
    dates <- selected_dates()

    data <- Bed_Status_History %>%
      filter(
        Snapshot_Date >= dates$start,
        Snapshot_Date <= dates$end
      )

    if (input$department_filter != "All Departments") {
      data <- data %>%
        filter(Department == input$department_filter)
    }

    data
  })


  # -------------------------------------------------------------------
  # 6. KPI CARDS: HOSPITAL OVERVIEW
  # -------------------------------------------------------------------

  output$kpi_patients <- renderValueBox({
    valueBox(
      value = format_number(nrow(patient_data())),
      subtitle = "Registered Patients",
      icon = icon("users"),
      color = "aqua"
    )
  })

  output$kpi_appointments <- renderValueBox({
    valueBox(
      value = format_number(nrow(appointment_data())),
      subtitle = "Appointments",
      icon = icon("calendar-check"),
      color = "blue"
    )
  })

  output$kpi_admissions <- renderValueBox({
    valueBox(
      value = format_number(nrow(admission_data())),
      subtitle = "Admissions",
      icon = icon("hospital"),
      color = "yellow"
    )
  })

  output$kpi_revenue <- renderValueBox({
    collected <- sum(financial_data()$Amount_Paid, na.rm = TRUE)

    valueBox(
      value = paste0("Rs. ", format_number(collected)),
      subtitle = "Revenue Collected",
      icon = icon("money-bill-wave"),
      color = "green"
    )
  })


  # -------------------------------------------------------------------
  # 7. NORMAL GRAPH: MONTHLY PATIENT REGISTRATIONS
  # -------------------------------------------------------------------

  # renderPlot() creates a regular, non-interactive ggplot graph.
  output$registration_line <- renderPlot({

    # Group registrations by month and count patients in each month.
    monthly_patients <- patient_data() %>%                              # Count patient registrations for each month.
      mutate(Month = month_start(Registration_Date)) %>%
      count(Month, name = "Patients")

    validate(
      need(nrow(monthly_patients) > 0, "No patient registrations in this period.")
    )

    # A line graph is suitable because the x-axis represents time.
    ggplot(
      monthly_patients,
      aes(x = Month, y = Patients, group = 1)
    ) +
      geom_line(linewidth = 1.1, color = "#167D9A") +
      geom_point(size = 2.5, color = "#167D9A") +
      labs(
        x = "Month",
        y = "Number of registrations"
      ) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })


  # -------------------------------------------------------------------
  # 8. NORMAL GRAPH: PATIENT AGE HISTOGRAM ON OVERVIEW
  # -------------------------------------------------------------------

  output$age_histogram_overview <- renderPlot({

    data <- patient_data()

    validate(
      need(nrow(data) > 0, "No patient records in this period.")
    )

    # A histogram shows how patient ages are distributed.
    ggplot(data, aes(x = Age)) +
      geom_histogram(
        binwidth = 10,
        fill = "#2A9D8F",
        color = "white"
      ) +
      labs(
        x = "Patient age (years)",
        y = "Number of patients"
      ) +
      theme_minimal(base_size = 12)
  })


  # -------------------------------------------------------------------
  # 9. ANIMATED GRAPH: MONTHLY PATIENT VISITS BY DEPARTMENT
  # -------------------------------------------------------------------

  # Keep the month slider synchronized with the appointments selected
  # by the date-range and department filters.
  observeEvent(appointment_data(), {
    data <- appointment_data()

    if (nrow(data) > 0) {
      available_months <- sort(unique(month_start(data$Appointment_Date))) # Find the months available for the visit animation.
      updateSliderInput(
        session,
        inputId = "visit_month_index",
        min = 1,
        max = length(available_months),
        value = length(available_months)
      )
    } else {
      updateSliderInput(
        session,
        inputId = "visit_month_index",
        min = 1,
        max = 1,
        value = 1
      )
    }
  }, ignoreInit = FALSE)

  # Keep the appointment animation slider aligned with the selected data.
  observeEvent(appointment_data(), {
    data <- appointment_data()
    if (nrow(data) > 0) {
      months <- sort(unique(month_start(data$Appointment_Date)))
      updateSliderInput(session, "appointment_month_index", min = 1,
                        max = length(months), value = length(months))
    } else {
      updateSliderInput(session, "appointment_month_index", min = 1, max = 1, value = 1)
    }
  }, ignoreInit = FALSE)

  # Animated monthly visits by department.
  # The Shiny slider's Play control advances the selected month. The graph
  # is redrawn from real monthly counts at every step, avoiding empty Plotly
  # animation frames and ensuring the department lines remain visible.
  # renderPlotly() creates an interactive Plotly graph.
  output$animated_visits <- renderPlotly({                          # renderPlotly() draws an interactive Plotly graph.

    data <- appointment_data()                                      # Start the filtered data set used by this page or calculation.

    validate(                                                       # validate() displays a helpful message when the data cannot produce a graph.
      need(nrow(data) > 0, "No appointment records in this period. Try a wider date range or another department.") # need() checks that a required condition is true before drawing the output.
    )

    monthly_visits <- data %>%                                      # Count appointments by month and department.
      mutate(Month = month_start(Appointment_Date)) %>%             # mutate() creates or updates columns in the data.
      count(Month, Department, name = "Monthly_Visits")             # count() counts how many rows belong to each group.

    all_months <- sort(unique(monthly_visits$Month))                # Store the months in chronological order for the animation.
    selected_index <- input$visit_month_index                       # Read the month currently selected on the animation slider.

    if (is.null(selected_index) || length(selected_index) == 0 ||
        is.na(selected_index)) {
      selected_index <- length(all_months)
    }

    selected_index <- max(1, min(as.integer(selected_index), length(all_months)))
    selected_month <- all_months[selected_index]                    # Find the actual date represented by the selected slider position.

    # Keep only months up to the currently selected animation month.
    visible_months <- all_months[all_months <= selected_month]      # Keep the months up to the currently selected animation month.

    animation_data <- tidyr::expand_grid(                           # expand_grid() creates every combination of the selected months and departments.
      Month = visible_months,
      Department = sort(unique(monthly_visits$Department))
    ) %>%                                                           # Pass the result from the previous step into the next function.
      left_join(monthly_visits, by = c("Month", "Department")) %>%  # left_join() combines tables while keeping every row from the left table.
      mutate(Monthly_Visits = tidyr::replace_na(Monthly_Visits, 0)) %>%
      arrange(Department, Month) %>%                                # arrange() sorts rows into the requested order.
      group_by(Department) %>%                                      # group_by() tells R which categories to calculate separately.
      mutate(Cumulative_Visits = cumsum(Monthly_Visits)) %>%        # cumsum() calculates a running total across the ordered months.
      ungroup()                                                     # ungroup() removes grouping after grouped calculations are finished.

    plot_ly(                                                        # plot_ly() starts an interactive Plotly graph.
      data = animation_data,
      x = ~Month,
      y = ~Cumulative_Visits,
      color = ~Department,                                          # Choose the colour used for this graph series or KPI.
      type = "scatter",
      mode = "lines+markers",
      hovertemplate = paste(
        "Department: %{fullData.name}<br>",
        "Month: %{x|%b %Y}<br>",
        "Cumulative visits: %{y}<extra></extra>"
      )
    ) %>%
      layout(                                                       # layout() sets graph titles, axes, legend and spacing.
        title = list(text = paste("Cumulative visits through", format(selected_month, "%B %Y"))),
        xaxis = list(title = "Month", type = "date"),
        yaxis = list(title = "Cumulative appointments", rangemode = "tozero"),
        legend = list(orientation = "h", y = -0.25),
        margin = list(t = 65, r = 35, b = 100, l = 65)
      )
  })

  # Display the user's completed biography in clearly separated sections.
  # renderUI() builds the biography text and section headings as HTML.
  output$biography_profile <- renderUI({
    tags$div(
      tags$h2("Zahra Hussain"),
      tags$p(
        style = "color: #167D9A; font-size: 17px; font-weight: 600;",
        "BS Statistics with Data Science | Fourth Semester"
      ),
      tags$hr(),

      tags$h3(icon("user", class = "text-primary"), " Introduction"),
      tags$p(
        "I am Zahra Hussain, a fourth-semester student pursuing a BS in Statistics with Data Science. I completed my O and A Levels with a Pre-Medical background before transitioning into Statistics and Data Science. I am developing my analytical, programming and problem-solving skills, and I am interested in exploring how data can be used to understand real-world problems."
      ),

      tags$h3(icon("graduation-cap", class = "text-primary"), " Education"),
      tags$ul(
        tags$li(tags$strong("Undergraduate: "), "BS Statistics with Data Science — currently in the fourth semester."),
        tags$li(tags$strong("Previous education: "), "O and A Levels, with a Pre-Medical background.")
      ),

      tags$h3(icon("laptop-code", class = "text-primary"), " Technical Skills"),
      tags$p("I work with the following tools and technologies:"),
      tags$ul(
        tags$li("R programming and statistical analysis"),
        tags$li("Python programming and data analysis"),
        tags$li("MySQL and database management"),
        tags$li("Microsoft Power BI and Excel"),
        tags$li("Integrating R and Python with Power BI, and using R to work with MySQL databases")
      ),

      tags$h3(icon("folder-open", class = "text-primary"), " Projects"),
      tags$p("I have completed multiple projects using R, MySQL and Power BI, applying these tools to data analysis, database work and visualisation."),
      tags$p(
        tags$strong("Explore my projects: "),
        tags$a(
          href = "https://github.com/zahrahussain774-bot?tab=repositories",
          target = "_blank",
          "View my GitHub repositories",
          icon("external-link-alt")
        )
      ),

      tags$h3(icon("users", class = "text-primary"), " Extracurricular Activities & Experience"),
      tags$ul(
        tags$li("Participated in research-related activities with NGOs."),
        tags$li("Served as Head of Publications at two NGOs."),
        tags$li("Served as Director of Publications for my school's Model United Nations (MUN)."),
        tags$li("Contributed articles that were published."),
        tags$li("Worked as part of my university society's social media team."),
        tags$li("Served as Head of Media for Infinity Hackathon, an inter-university technology competition.")
      ),
      tags$p("I have not completed a formal internship yet; I am continuing to build my skills through academic projects and extracurricular experience."),

      tags$h3(icon("heart", class = "text-primary"), " Interests & Hobbies"),
      tags$p("Outside academics, I enjoy playing video games, especially FIFA, baking, creating crafts with pipe cleaners, and making, editing and sharing social media reels. I also enjoy content creation and connecting with an online audience."),

      tags$h3(icon("bullseye", class = "text-primary"), " Goals"),
      tags$p("I aim to strengthen my technical abilities, gain practical experience and explore opportunities that bring together statistics, data science, technology, research and creativity.")
    )
  })


  # -------------------------------------------------------------------
  # 10. OVERVIEW SUMMARY TABLE
  # -------------------------------------------------------------------

  # renderDT() creates an interactive table using the DT package.
  output$overview_summary_table <- renderDT({                       # renderDT() creates an interactive data table.

    # Calculate important measures to place in one summary table.
    patients <- patient_data()                                      # Save the filtered patient records for the summary table.
    appointments <- appointment_data()                              # Save the filtered appointment records for the summary table.
    admissions <- admission_data()                                  # Save the filtered admission records for the summary table.
    finances <- financial_data()                                    # Save the filtered financial records for the summary table.

    summary_data <- data.frame(                                     # Build the rows and results displayed in this summary table.
      Measure = c(
        "Registered patients",
        "Appointments",
        "Completed appointments",
        "Admissions",
        "Average patient age",
        "Average appointment waiting time (minutes)",
        "Revenue collected (Rs.)"
      ),
      Result = c(
        format_number(nrow(patients)),
        format_number(nrow(appointments)),
        format_number(sum(
          appointments$Appointment_Status == "Completed",
          na.rm = TRUE
        )),
        format_number(nrow(admissions)),
        format_number(safe_mean(patients$Age), 1),
        format_number(safe_mean(appointments$Waiting_Time), 1),
        format_number(sum(finances$Amount_Paid, na.rm = TRUE))
      )
    )

    datatable(                                                      # datatable() turns a data frame into a searchable/sortable table.
      summary_data,
      rownames = FALSE,
      options = list(                                               # Set the table display options.
        searching = FALSE,
        paging = FALSE,
        info = FALSE,
        dom = "t"
      )
    )
  })


  # -------------------------------------------------------------------
  # 11. KPI CARDS: PATIENT ANALYTICS
  # -------------------------------------------------------------------

  output$kpi_patient_total <- renderValueBox({                      # renderValueBox() creates the KPI card that matches this UI output ID.
    valueBox(                                                       # valueBox() defines the number, label, icon and colour shown in a KPI card.
      value = format_number(nrow(patient_data())),
      subtitle = "Patients in selected period",
      icon = icon("user"),
      color = "aqua"
    )
  })

  output$kpi_average_age <- renderValueBox({
    avg_age <- safe_mean(patient_data()$Age)                        # Calculate the average age of the selected patients.

    valueBox(
      value = paste0(format_number(avg_age, 1), " years"),
      subtitle = "Average patient age",
      icon = icon("birthday-cake"),
      color = "blue"
    )
  })

  output$kpi_female_share <- renderValueBox({
    data <- patient_data()

    female_share <- if (nrow(data) == 0) {                          # Calculate the percentage of selected patients who are female.
      0
    } else {
      mean(data$Gender == "Female", na.rm = TRUE) * 100
    }

    valueBox(
      value = paste0(format_number(female_share, 1), "%"),
      subtitle = "Female share of selected patients",
      icon = icon("users"),
      color = "purple"
    )
  })


  # -------------------------------------------------------------------
  # 12. NORMAL GRAPH: PATIENT AGE DISTRIBUTION
  # -------------------------------------------------------------------

  output$patient_age_histogram <- renderPlot({                      # renderPlot() draws a regular, non-interactive ggplot graph.

    data <- patient_data()

    validate(
      need(nrow(data) > 0, "No patient records in this period.")
    )

    ggplot(data, aes(x = Age)) +                                    # ggplot() starts a graph and aes() maps data columns to visual axes.
      geom_histogram(                                               # geom_histogram() groups numeric values into bins and counts them.
        binwidth = 5,
        fill = "#457B9D",
        color = "white"
      ) +
      labs(                                                         # Set the graph axis labels and other text.
        x = "Age (years)",
        y = "Number of patients"
      ) +
      theme_minimal(base_size = 12)                                 # Apply a clean, minimal graph style.
  })


  # -------------------------------------------------------------------
  # 13. NORMAL GRAPH: PATIENT AGE BY GENDER
  # -------------------------------------------------------------------

  output$age_gender_boxplot <- renderPlot({

    data <- patient_data()

    validate(
      need(nrow(data) > 0, "No patient records in this period.")
    )

    # A boxplot compares the age distributions across gender groups.
    ggplot(data, aes(x = Gender, y = Age, fill = Gender)) +
      geom_boxplot(alpha = 0.65, outlier.shape = 16, outlier.size = 1.2, # geom_boxplot() compares medians, spread and possible outliers.
                   show.legend = FALSE, width = 0.55) +
      labs(
        x = "Gender",
        y = "Age (years)"
      ) +
      theme_minimal(base_size = 12)
  })


  # -------------------------------------------------------------------
  # 14. NORMAL GRAPH: AGE AND APPOINTMENT WAITING TIME
  # -------------------------------------------------------------------

  output$age_wait_scatter <- renderPlot({

    # Join appointments with patients using Patient_ID.
    # This adds each patient's age and gender to their appointment record.
    joined_data <- appointment_data() %>%                               # Join appointments to patient records so each appointment has age and gender.
      inner_join(
        patient_data() %>% select(Patient_ID, Age, Gender),
        by = "Patient_ID"
      )

    validate(
      need(nrow(joined_data) > 0, "No matching patient and appointment records.")
    )

    # A scatter plot displays the relationship between two numeric variables.
    ggplot(
      joined_data,
      aes(
        x = Age,
        y = Waiting_Time,
        color = Gender
      )
    ) +
      geom_point(alpha = 0.65, size = 2) +
      labs(
        x = "Patient age (years)",
        y = "Waiting time (minutes)",
        color = "Gender"
      ) +
      theme_minimal(base_size = 12)
  })


  # -------------------------------------------------------------------
  # 15. PATIENT DATA TABLE
  # -------------------------------------------------------------------

  output$patient_data_table <- renderDT({

    # Display patient records with search, sorting and pagination.
    datatable(
      patient_data(),
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 8,
        scrollX = TRUE
      )
    )
  })


  # -------------------------------------------------------------------
  # 16. PATIENT SUMMARY TABLE
  # -------------------------------------------------------------------

  output$patient_summary_table <- renderDT({

    # Summarise patient count and mean age for each gender.
    summary_data <- patient_data() %>%
      group_by(Gender) %>%
      summarise(
        Number_of_Patients = n(),
        Average_Age = round(mean(Age, na.rm = TRUE), 1),
        Minimum_Age = if (all(is.na(Age))) NA_real_ else min(Age, na.rm = TRUE),
        Maximum_Age = if (all(is.na(Age))) NA_real_ else max(Age, na.rm = TRUE),
        .groups = "drop"
      )

    datatable(
      summary_data,
      rownames = FALSE,
      options = list(
        searching = FALSE,
        paging = FALSE,
        info = FALSE,
        dom = "t"
      )
    )
  })


  # -------------------------------------------------------------------
  # 17. KPI CARDS: HOSPITAL OPERATIONS
  # -------------------------------------------------------------------

  output$kpi_average_stay <- renderValueBox({

    avg_stay <- safe_mean(admission_data()$Length_of_Stay)

    valueBox(
      value = paste0(format_number(avg_stay, 1), " days"),
      subtitle = "Average length of stay",
      icon = icon("clock"),
      color = "aqua"
    )
  })

  output$kpi_completion_rate <- renderValueBox({

    data <- appointment_data()

    completion_rate <- if (nrow(data) == 0) {
      0
    } else {
      mean(data$Appointment_Status == "Completed", na.rm = TRUE) * 100
    }

    valueBox(
      value = paste0(format_number(completion_rate, 1), "%"),
      subtitle = "Appointment completion rate",
      icon = icon("check-circle"),
      color = "green"
    )
  })

  output$kpi_waiting_time <- renderValueBox({

    avg_wait <- safe_mean(appointment_data()$Waiting_Time)

    valueBox(
      value = paste0(format_number(avg_wait, 1), " min"),
      subtitle = "Average waiting time",
      icon = icon("hourglass-half"),
      color = "yellow"
    )
  })

  output$kpi_bed_occupancy <- renderValueBox({

    data <- bed_history_data()

    if (nrow(data) == 0) {
      occupancy_rate <- 0
    } else {
      latest_date <- max(data$Snapshot_Date, na.rm = TRUE)

      latest_data <- data %>%                                           # Keep only bed records from the latest snapshot date.
        filter(Snapshot_Date == latest_date)

      occupancy_rate <- mean(
        latest_data$Bed_Status == "Occupied",
        na.rm = TRUE
      ) * 100
    }

    valueBox(
      value = paste0(format_number(occupancy_rate, 1), "%"),
      subtitle = "Latest bed occupancy",
      icon = icon("bed"),
      color = "blue"
    )
  })


  # -------------------------------------------------------------------
  # 18. NORMAL GRAPH: MONTHLY REVENUE TREND
  # -------------------------------------------------------------------

  output$monthly_revenue_line <- renderPlot({

    # Group financial transactions by month and add the amount collected.
    monthly_revenue <- financial_data() %>%                             # Group financial records by month and add up the amount paid.
      mutate(Month = month_start(Transaction_Date)) %>%
      group_by(Month) %>%
      summarise(
        Revenue_Collected = sum(Amount_Paid, na.rm = TRUE),
        .groups = "drop"
      )

    validate(
      need(nrow(monthly_revenue) > 0, "No financial transactions in this period.")
    )

    # A line graph shows how revenue changes over time.
    ggplot(
      monthly_revenue,
      aes(x = Month, y = Revenue_Collected, group = 1)
    ) +
      geom_line(linewidth = 1.1, color = "#218C74") +
      geom_point(size = 2.5, color = "#218C74") +
      labs(
        x = "Month",
        y = "Revenue collected (Rs.)"
      ) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })


  # -------------------------------------------------------------------
  # 19. NORMAL GRAPH: WAITING TIME BY DEPARTMENT
  # -------------------------------------------------------------------

  output$waiting_time_boxplot <- renderPlot({

    data <- appointment_data()

    validate(
      need(nrow(data) > 0, "No appointment records in this period.")
    )

    # Boxplots compare the spread and median waiting time across departments.
    ggplot(
      data,
      aes(x = Department, y = Waiting_Time, fill = Department)
    ) +
      geom_boxplot(show.legend = FALSE, alpha = 0.75) +
      labs(
        x = "Department",
        y = "Waiting time (minutes)"
      ) +
      coord_flip() +
      theme_minimal(base_size = 11)
  })


  # -------------------------------------------------------------------
  # 20. ANIMATED GRAPH: MONTHLY BED OCCUPANCY
  # -------------------------------------------------------------------

  output$animated_bed_occupancy <- renderPlotly({

    data <- bed_history_data()

    validate(
      need(nrow(data) > 0, "No bed-status history in this period.")
    )

    # Calculate the occupancy percentage for each department and month.
    # Occupancy = occupied beds / total beds * 100.
    monthly_occupancy <- data %>%
      group_by(Snapshot_Date, Department) %>%
      summarise(
        Total_Beds = n(),
        Occupied_Beds = sum(Bed_Status == "Occupied"),
        Occupancy_Rate = 100 * Occupied_Beds / Total_Beds,
        .groups = "drop"
      ) %>%
      mutate(
        Snapshot_Label = format(Snapshot_Date, "%b %Y")
      ) %>%
      arrange(Snapshot_Date, Department)

    # Ensure the animation follows date order rather than alphabetic order.
    date_order <- unique(monthly_occupancy$Snapshot_Label)

    monthly_occupancy$Snapshot_Label <- factor(
      monthly_occupancy$Snapshot_Label,
      levels = date_order
    )

    # Each frame shows the occupancy percentage for every department
    # at that monthly snapshot.
    plot_ly(
      data = monthly_occupancy,
      x = ~Department,
      y = ~Occupancy_Rate,
      color = ~Department,
      frame = ~Snapshot_Label,
      type = "scatter",
      mode = "markers",
      marker = list(size = 16),
      text = ~paste0(
        "Department: ", Department,
        "<br>Month: ", Snapshot_Label,
        "<br>Occupied beds: ", Occupied_Beds,
        "<br>Total beds: ", Total_Beds,
        "<br>Occupancy: ", round(Occupancy_Rate, 1), "%"
      ),
      hoverinfo = "text"
    ) %>%
      layout(
        xaxis = list(title = "Department"),
        yaxis = list(
          title = "Bed occupancy (%)",
          range = c(0, 100)
        ),
        showlegend = FALSE
      ) %>%
      # Add space at the bottom so the slider and Play button are not clipped.
      layout(
        margin = list(t = 40, r = 40, b = 115, l = 60)
      ) %>%
      # Set the speed of the monthly bed-occupancy animation.
      animation_opts(
        frame = 800,
        transition = 0,
        redraw = TRUE,
        mode = "immediate"
      ) %>%
      # Place a labelled Play button to the right of the timeline.
      animation_button(
        label = "PLAY",
        x = 0.98,
        xanchor = "right",
        y = 0,
        yanchor = "bottom"
      ) %>%
      # Add the month slider to the left of the Play button.
      animation_slider(
        currentvalue = list(prefix = "Monthly snapshot: "),
        x = 0.05,
        len = 0.78,
        y = 0,
        pad = list(t = 45)
      )
  })


  # -------------------------------------------------------------------
  # FINANCIAL ANALYTICS: KPI CARDS AND NORMAL GRAPHS
  # -------------------------------------------------------------------

  # Each renderValueBox() below creates one financial KPI card.
  output$fin_total_billed <- renderValueBox({
    total_billed <- sum(financial_data()$Total_Bill, na.rm = TRUE)
    valueBox(
      paste0("Rs. ", format_number(total_billed)),
      "Total billed",
      icon = icon("file-invoice"),
      color = "blue"
    )
  })

  output$fin_total_collected <- renderValueBox({
    total_collected <- sum(financial_data()$Amount_Paid, na.rm = TRUE)
    valueBox(
      paste0("Rs. ", format_number(total_collected)),
      "Amount collected",
      icon = icon("money-bill-wave"),
      color = "green"
    )
  })

  output$fin_outstanding <- renderValueBox({
    data <- financial_data()
    outstanding <- sum(data$Total_Bill - data$Amount_Paid, na.rm = TRUE)
    valueBox(
      paste0("Rs. ", format_number(outstanding)),
      "Outstanding balance",
      icon = icon("hourglass-half"),
      color = "yellow"
    )
  })

  # Summarise collected revenue by month, then display it as a line graph.
  output$financial_monthly_line <- renderPlot({
    data <- financial_data()
    validate(need(nrow(data) > 0, "No financial transactions in the selected period."))

    monthly <- data %>%
      mutate(Month = month_start(Transaction_Date)) %>%
      group_by(Month) %>%
      summarise(Collected = sum(Amount_Paid, na.rm = TRUE), .groups = "drop")

    ggplot(monthly, aes(x = Month, y = Collected, group = 1)) +
      geom_line(linewidth = 1.1, color = "#218C74") +
      geom_point(size = 2.5, color = "#218C74") +
      scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
      labs(x = "Month", y = "Revenue collected (Rs.)") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  # A histogram shows how the paid transaction amounts are distributed.
  output$financial_amount_hist <- renderPlot({
    data <- financial_data()
    validate(need(nrow(data) > 0, "No financial transactions in the selected period."))

    ggplot(data, aes(x = Amount_Paid)) +
      geom_histogram(bins = 20, fill = "#6C8EBF", color = "white") +
      labs(x = "Amount paid (Rs.)", y = "Transactions") +
      theme_minimal()
  })

  # Display financial records in a searchable table and format money columns.
  output$financial_page_table <- renderDT({
    datatable(
      financial_data(),
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 8, scrollX = TRUE)
    ) %>%
      formatCurrency(
        c("Total_Bill", "Amount_Paid"),
        currency = "Rs. ",
        digits = 0
      )
  })

  # -------------------------------------------------------------------
  # APPOINTMENTS AND SERVICES: KPI CARDS, NORMAL AND ANIMATED GRAPHS
  # -------------------------------------------------------------------

  output$appt_total_kpi <- renderValueBox({
    valueBox(
      format_number(nrow(appointment_data())),
      "Total appointments",
      icon = icon("calendar"),
      color = "aqua"
    )
  })

  output$appt_completed_kpi <- renderValueBox({
    data <- appointment_data()
    completion_rate <- if (nrow(data) == 0) {
      0
    } else {
      mean(data$Appointment_Status == "Completed", na.rm = TRUE) * 100
    }

    valueBox(
      paste0(format_number(completion_rate, 1), "%"),
      "Completed appointment rate",
      icon = icon("check-circle"),
      color = "green"
    )
  })

  output$appt_wait_kpi <- renderValueBox({
    average_wait <- safe_mean(appointment_data()$Waiting_Time)
    valueBox(
      paste0(format_number(average_wait, 1), " min"),
      "Average waiting time",
      icon = icon("clock"),
      color = "yellow"
    )
  })

  # Count appointments by month and display the monthly trend.
  output$appointment_monthly_line <- renderPlot({
    data <- appointment_data()
    validate(need(nrow(data) > 0, "No appointments in the selected period."))

    monthly <- data %>%
      mutate(Month = month_start(Appointment_Date)) %>%
      count(Month, name = "Appointments")

    ggplot(monthly, aes(x = Month, y = Appointments, group = 1)) +
      geom_line(linewidth = 1.1, color = "#167D9A") +
      geom_point(size = 2.5, color = "#167D9A") +
      scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
      labs(x = "Month", y = "Number of appointments") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  # A histogram shows the distribution of appointment waiting times.
  output$appointment_wait_hist <- renderPlot({
    data <- appointment_data()
    validate(need(nrow(data) > 0, "No appointments in the selected period."))

    ggplot(data, aes(x = Waiting_Time)) +
      geom_histogram(binwidth = 5, fill = "#A67C9D", color = "white") +
      labs(x = "Waiting time (minutes)", y = "Appointments") +
      theme_minimal()
  })

  # This interactive graph shows cumulative appointments by department.
  output$animated_appointment_activity <- renderPlotly({
    data <- appointment_data()
    validate(need(nrow(data) > 0, "No appointments in the selected period."))

    monthly <- data %>%
      mutate(Month = month_start(Appointment_Date)) %>%
      count(Month, Department, name = "Appointments")

    months <- sort(unique(monthly$Month))
    selected_index <- input$appointment_month_index

    if (is.null(selected_index) || is.na(selected_index)) {
      selected_index <- length(months)
    }

    selected_index <- max(1, min(as.integer(selected_index), length(months)))
    visible_months <- months[seq_len(selected_index)]

    # Create every month/department combination so missing months count as 0.
    plot_data <- tidyr::expand_grid(
      Month = visible_months,
      Department = sort(unique(monthly$Department))
    ) %>%
      left_join(monthly, by = c("Month", "Department")) %>%
      mutate(Appointments = tidyr::replace_na(Appointments, 0)) %>%
      arrange(Department, Month) %>%
      group_by(Department) %>%
      mutate(Cumulative = cumsum(Appointments)) %>%
      ungroup()

    plot_ly(
      plot_data,
      x = ~Month,
      y = ~Cumulative,
      color = ~Department,
      type = "scatter",
      mode = "lines+markers"
    ) %>%
      layout(
        title = paste("Cumulative appointments through", format(visible_months[length(visible_months)], "%B %Y")),
        xaxis = list(title = "Month", type = "date"),
        yaxis = list(title = "Cumulative appointments", rangemode = "tozero"),
        legend = list(orientation = "h", y = -0.25),
        margin = list(t = 60, b = 100)
      )
  })

  # Show appointment records in a searchable, sortable table.
  output$appointments_page_table <- renderDT({
    datatable(
      appointment_data(),
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 8, scrollX = TRUE)
    )
  })

  # -------------------------------------------------------------------
  # COMPLETE DASHBOARD SUMMARY: consolidated KPI cards and table
  # -------------------------------------------------------------------
  # Collect filtered data once so all summary cards use the same values.
  dashboard_kpis <- reactive({                                          # Collect the filtered records and shared summary measures for the final page.
    patients <- patient_data()
    appointments <- appointment_data()
    admissions <- admission_data()
    finances <- financial_data()
    bed_data <- bed_history_data()

    # Find the latest bed snapshot inside the selected date range.
    latest_date <- if (nrow(bed_data) > 0) {
      max(bed_data$Snapshot_Date, na.rm = TRUE)
    } else {
      as.Date(NA)
    }

    latest_beds <- if (nrow(bed_data) > 0) {
      bed_data %>% filter(Snapshot_Date == latest_date)
    } else {
      bed_data
    }

    # Occupancy is occupied beds divided by all beds, expressed as a percent.
    occupancy <- if (nrow(latest_beds) > 0) {
      mean(latest_beds$Bed_Status == "Occupied", na.rm = TRUE) * 100
    } else {
      0
    }

    # Apply the department filter to staff records as well.
    staff <- Staff
    if (input$department_filter != "All Departments") {
      staff <- staff %>% filter(Department == input$department_filter)
    }

    list(
      p = patients,
      a = appointments,
      ad = admissions,
      f = finances,
      staff = staff,
      occ = occupancy
    )
  })

  # The following eight outputs all follow the same renderValueBox() pattern.
  # Explain the pattern once in the video; each card below uses a different measure.
  output$summary_patients <- renderValueBox({
    data <- dashboard_kpis()
    valueBox(format_number(nrow(data$p)), "Registered patients",
             icon = icon("users"), color = "aqua")
  })

  output$summary_appointments <- renderValueBox({
    data <- dashboard_kpis()
    valueBox(format_number(nrow(data$a)), "Appointments",
             icon = icon("calendar"), color = "blue")
  })

  output$summary_admissions <- renderValueBox({
    data <- dashboard_kpis()
    valueBox(format_number(nrow(data$ad)), "Admissions",
             icon = icon("hospital"), color = "yellow")
  })

  output$summary_staff <- renderValueBox({
    data <- dashboard_kpis()
    valueBox(format_number(nrow(data$staff)), "Staff records",
             icon = icon("user-md"), color = "purple")
  })

  output$summary_revenue <- renderValueBox({
    data <- dashboard_kpis()
    revenue <- sum(data$f$Amount_Paid, na.rm = TRUE)
    valueBox(paste0("Rs. ", format_number(revenue)), "Revenue collected",
             icon = icon("money-bill-wave"), color = "green")
  })

  output$summary_completion <- renderValueBox({
    data <- dashboard_kpis()
    completion_rate <- if (nrow(data$a) == 0) {
      0
    } else {
      mean(data$a$Appointment_Status == "Completed", na.rm = TRUE) * 100
    }
    valueBox(paste0(format_number(completion_rate, 1), "%"), "Appointment completion",
             icon = icon("check-circle"), color = "teal")
  })

  output$summary_wait <- renderValueBox({
    data <- dashboard_kpis()
    average_wait <- safe_mean(data$a$Waiting_Time)
    valueBox(paste0(format_number(average_wait, 1), " min"), "Average waiting time",
             icon = icon("clock"), color = "olive")
  })

  output$summary_occupancy <- renderValueBox({
    data <- dashboard_kpis()
    valueBox(paste0(format_number(data$occ, 1), "%"), "Latest bed occupancy",
             icon = icon("bed"), color = "navy")
  })
  output$whole_dashboard_summary_table <- renderDT({
    d<-dashboard_kpis()
    summary <- data.frame(
      Dashboard_Area=c("Hospital Overview","Patient Analytics","Hospital Operations","Financial Analytics","Appointments & Services"),
      Key_Measure=c("Registered patients and admissions","Average age and patient demographics","Average stay, waiting time and bed occupancy","Total billed, revenue collected and outstanding balance","Appointment volume, completion rate and waiting time"),
      Result=c(
        paste(format_number(nrow(d$p)),"patients;",format_number(nrow(d$ad)),"admissions"),
        paste(format_number(safe_mean(d$p$Age),1),"years average age;",format_number(nrow(d$p)),"patients"),
        paste(format_number(safe_mean(d$ad$Length_of_Stay),1),"days average stay;",format_number(d$occ,1),"% occupancy"),
        paste("Rs.",format_number(sum(d$f$Amount_Paid,na.rm=TRUE)),"collected; Rs.",format_number(sum(d$f$Total_Bill-d$f$Amount_Paid,na.rm=TRUE)),"outstanding"),
        paste(format_number(nrow(d$a)),"appointments;",format_number(if(nrow(d$a)==0) 0 else mean(d$a$Appointment_Status=="Completed",na.rm=TRUE)*100,1),"% completed")
      )
    )
    datatable(summary, rownames=FALSE, options=list(dom="t", paging=FALSE, searching=FALSE, info=FALSE))
  })

  # -------------------------------------------------------------------
  # 21. APPOINTMENT DATA TABLE
  # -------------------------------------------------------------------

  output$appointment_data_table <- renderDT({

    datatable(
      appointment_data(),
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 8,
        scrollX = TRUE
      )
    )
  })


  # -------------------------------------------------------------------
  # 22. FINANCIAL DATA TABLE
  # -------------------------------------------------------------------

  output$financial_data_table <- renderDT({

    # Show all transaction fields in a searchable table.
    datatable(
      financial_data(),
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 8,
        scrollX = TRUE
      )
    ) %>%
      formatCurrency(
        columns = c(
          "Consultation_Fee",
          "Treatment_Cost",
          "Medication_Cost",
          "Laboratory_Cost",
          "Total_Bill",
          "Amount_Paid"
        ),
        currency = "Rs. ",
        digits = 0
      )
  })


  # -------------------------------------------------------------------
  # 23. FINAL MANAGEMENT SUMMARY TABLE BY DEPARTMENT
  # -------------------------------------------------------------------

  output$management_summary_table <- renderDT({

    # Prepare appointment measures for every department.
    appointment_summary <- appointment_data() %>%                       # Summarise appointment counts and performance for each department.
      group_by(Department) %>%
      summarise(
        Total_Appointments = n(),
        Completion_Rate = round(
          mean(Appointment_Status == "Completed", na.rm = TRUE) * 100,
          1
        ),
        Average_Waiting_Time = round(
          mean(Waiting_Time, na.rm = TRUE),
          1
        ),
        .groups = "drop"
      )

    # Prepare revenue measures for every department.
    revenue_summary <- financial_data() %>%                             # Summarise revenue collected and outstanding balances for each department.
      group_by(Department) %>%
      summarise(
        Revenue_Collected = sum(Amount_Paid, na.rm = TRUE),
        Outstanding_Amount = sum(
          Total_Bill - Amount_Paid,
          na.rm = TRUE
        ),
        .groups = "drop"
      )

    # Use the latest selected bed snapshot for the occupancy summary.
    bed_data <- bed_history_data()

    if (nrow(bed_data) > 0) {

      latest_date <- max(bed_data$Snapshot_Date, na.rm = TRUE)

      bed_summary <- bed_data %>%
        filter(Snapshot_Date == latest_date) %>%
        group_by(Department) %>%
        summarise(
          Total_Beds = n(),
          Occupied_Beds = sum(Bed_Status == "Occupied"),
          Bed_Occupancy_Rate = round(
            100 * Occupied_Beds / Total_Beds,
            1
          ),
          .groups = "drop"
        )

    } else {

      # Create an empty bed summary if there are no dates in the selection.
      bed_summary <- data.frame(
        Department = character(),
        Total_Beds = numeric(),
        Occupied_Beds = numeric(),
        Bed_Occupancy_Rate = numeric()
      )
    }

    # Combine the three summaries using Department as the common key.
    management_summary <- full_join(                                    # Combine appointment, financial and bed summaries into one department-level table.
      appointment_summary,
      revenue_summary,
      by = "Department"
    ) %>%
      full_join(
        bed_summary,
        by = "Department"
      ) %>%
      arrange(Department)

    # Replace missing numeric values with zero for readability.
    numeric_columns <- vapply(management_summary, is.numeric, logical(1)) # Identify numeric columns so missing numeric values can be replaced with zero.

    management_summary[numeric_columns] <- lapply(
      management_summary[numeric_columns],
      function(x) tidyr::replace_na(x, 0)
    )

    datatable(
      management_summary,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        searching = TRUE,
        scrollX = TRUE
      )
    )
  })

}


# ---------------------------------------------------------------------
# 24. RUN THE SHINY APPLICATION
# ---------------------------------------------------------------------

# shinyApp() starts the dashboard by connecting the UI and server objects.
# Run this final command after the data generator has created the datasets.

shinyApp(
  ui = ui,
  server = server
)

# =====================================================================
# END OF ANALYTICS DASHBOARD CODE
# =====================================================================
