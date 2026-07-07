# Install if needed
# install.packages(c("shiny","shinydashboard","DT","ggplot2","dplyr"))

library(shiny)
library(shinydashboard)
library(DT)
library(ggplot2)
library(dplyr)

# --- Data Setup ---
payments_display <- payments[, c(
  "RegNo","Name","Course","Hostelfees","AmountPaid","Balance","Status","DatePaid"
)]

# --- UI ---
ui <- dashboardPage(
  skin = "blue",   # professional theme
  dashboardHeader(title = "Hostel Business Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("tachometer-alt")),
      menuItem("Manage Records", tabName = "crud", icon = icon("edit")),
      menuItem("Visualizations", tabName = "viz", icon = icon("chart-bar"))
    )
  ),
  
  dashboardBody(
    tabItems(
      # --- Dashboard Tab ---
      tabItem(tabName = "dashboard",
              fluidRow(
                valueBoxOutput("total_students"),
                valueBoxOutput("cleared"),
                valueBoxOutput("pending"),
                valueBoxOutput("outstanding_balance")
              ),
              fluidRow(
                box(title="All Records", width=12, status="primary", solidHeader=TRUE,
                    DTOutput("all_records"))
              )
      ),
      
      # --- CRUD Tab ---
      tabItem(tabName = "crud",
              fluidRow(
                box(title = "Add / Update Student Payment", width = 6, status="warning", solidHeader=TRUE,
                    textInput("regno", "Registration Number"),
                    textInput("name", "Name"),
                    textInput("course", "Course"),
                    numericInput("hostelfees", "Hostel Fees", value = 1000000),
                    numericInput("amountpaid", "Amount Paid", value = 0),
                    dateInput("datepaid", "Date Paid", value = Sys.Date()),
                    actionButton("create", "Create"),
                    actionButton("update", "Update"),
                    actionButton("delete", "Delete")
                ),
                box(title = "Search Record (Auto Filter)", width = 6, status="info", solidHeader=TRUE,
                    textInput("search_regno", "Type Registration Number"),
                    DTOutput("search_result")
                )
              )
      ),
      
      # --- Visualization Tab ---
      tabItem(tabName = "viz",
              fluidRow(
                box(title = "Payment Status Pie Chart", width = 6, status="success", solidHeader=TRUE,
                    plotOutput("pie_status")),
                box(title = "Balance Bar Plot", width = 6, status="danger", solidHeader=TRUE,
                    plotOutput("bar_balance"))
              ),
              fluidRow(
                box(title = "Amount Paid by Course", width = 12, status="primary", solidHeader=TRUE,
                    plotOutput("bar_course"))
              )
      )
    )
  )
)

# --- Server ---
server <- function(input, output, session) {
  rv <- reactiveValues(data = payments_display)
  
  # KPI summary cards
  output$total_students <- renderValueBox({
    valueBox(nrow(rv$data), "Total Students", icon = icon("users"), color = "blue")
  })
  
  output$cleared <- renderValueBox({
    valueBox(sum(rv$data$Status == "Cleared"), "Cleared", icon = icon("check-circle"), color = "green")
  })
  
  output$pending <- renderValueBox({
    valueBox(sum(rv$data$Status == "Balance Remaining"), "Pending", icon = icon("exclamation-circle"), color = "orange")
  })
  
  output$outstanding_balance <- renderValueBox({
    valueBox(sum(rv$data$Balance), "Outstanding Balance UGX", icon = icon("money-bill"), color = "red")
  })
  
  # Display all records
  output$all_records <- renderDT({
    datatable(rv$data, options = list(pageLength = 10, autoWidth = TRUE))
  })
  
  # Auto search (reactive filter)
  output$search_result <- renderDT({
    datatable(rv$data %>% filter(grepl(input$search_regno, RegNo)),
              options = list(dom = 't'))
  })
  
  # Create record
  observeEvent(input$create, {
    req(input$regno, input$name) # validation
    new_record <- data.frame(
      RegNo = input$regno,
      Name = input$name,
      Course = input$course,
      Hostelfees = input$hostelfees,
      AmountPaid = input$amountpaid,
      Balance = input$hostelfees - input$amountpaid,
      Status = ifelse(input$hostelfees - input$amountpaid == 0, "Cleared", "Balance Remaining"),
      DatePaid = input$datepaid
    )
    rv$data <- rbind(rv$data, new_record)
    showNotification("Record created successfully!", type="message")
  })
  
  # Update record
  observeEvent(input$update, {
    rv$data <- rv$data %>% 
      mutate(
        Name = ifelse(RegNo == input$regno, input$name, Name),
        Course = ifelse(RegNo == input$regno, input$course, Course),
        Hostelfees = ifelse(RegNo == input$regno, input$hostelfees, Hostelfees),
        AmountPaid = ifelse(RegNo == input$regno, input$amountpaid, AmountPaid),
        Balance = ifelse(RegNo == input$regno, input$hostelfees - input$amountpaid, Balance),
        Status = ifelse(RegNo == input$regno, 
                        ifelse(input$hostelfees - input$amountpaid == 0, "Cleared", "Balance Remaining"), Status),
        DatePaid = ifelse(RegNo == input$regno, input$datepaid, DatePaid)
      )
    showNotification("Record updated successfully!", type="message")
  })
  
  # Delete record
  observeEvent(input$delete, {
    rv$data <- rv$data %>% filter(RegNo != input$regno)
    showNotification("Record deleted successfully!", type="error")
  })
  
  # --- Visualizations ---
  output$pie_status <- renderPlot({
    ggplot(rv$data, aes(x = "", fill = Status)) +
      geom_bar(width = 1) +
      coord_polar("y") +
      theme_void() +
      labs(title = "Payment Status Distribution")
  })
  
  output$bar_balance <- renderPlot({
    ggplot(rv$data, aes(x = Name, y = Balance, fill = Status)) +
      geom_bar(stat = "identity") +
      theme_minimal() +
      labs(title = "Balances per Student", x = "Student", y = "Balance")
  })
  
  output$bar_course <- renderPlot({
    ggplot(rv$data, aes(x = Course, y = AmountPaid, fill = Course)) +
      geom_bar(stat = "identity") +
      theme_minimal() +
      labs(title = "Amount Paid by Course", x = "Course", y = "Amount Paid") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
}

shinyApp(ui = ui, server = server)
rsconnect::forget()
rsconnect::deployApp(appPrimaryDoc = "hostelmgtdashboard.R", appType = "shiny")

