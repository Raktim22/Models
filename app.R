library(shiny)
library(BH)
require(markdown)
library(DT)
library(readxl)
library(scatterplot3d)
library(rgl)



# Define UI for app that draws a histogram ----
ui <- fluidPage(

  # App title ----
  titlePanel("Automation Savings"),

  # Sidebar layout with input and output definitions ----
  sidebarLayout(

    # Sidebar panel for inputs ----
    sidebarPanel(

      # Input: Slider for different Quarters ----      
      sliderInput(inputId = "Quarter",
                  label = "Quarters",
                  min = 1,
                  max = 4,
                  value = 2),
                  
      # Input: Input for different Projects ----              
            
      checkboxInput("All", "All Applications", FALSE),
      verbatimTextOutput("All Applications"),
      
      conditionalPanel(
      condition = "input.All == false",
      selectInput("project", "Application:", c("PDAR"="PDAR", "NG Mod" = "NGM", "LW WTX" = "LW", "AFT" = "AFT", "GRADS" = "GRADS", "EDCD Maintenance" = "EDCDM", "ESS" = "ESS", "GRADS Maintenance" = "GRADM", "SAA" = "SAA")),
      helpText("Select from the list of projects")
      )
      
    ),

    # Main panel for displaying outputs ----
    mainPanel(
    		#tabsetPanel(   
		                
		                #tabPanel("Savings",
		                 # h4('Cumulative Savings', align = "center"),	
		                 # plotOutput("distPlot", width = "600px")
		                  #plotOutput("distPlot")                  
		                #),
		                                
		                #tabPanel("Auto vs Manual", "This panel is intentionally left blank",plotOutput("barPlot")),
		                
		                #tabPanel('Data', DT::dataTableOutput('ex1')),
		                
		                #tabPanel ('ABC',
		                  
		               #)    
		                   
		                   
		                
          	#),
          	wellPanel (
		                    fluidRow(
		                    h4("Savings - Manual vs Automation", align="center"),
				       column(6,
				         plotOutput("distPlot", height = "600px")
				       ),
				       column(6,
				         plotOutput("barPlot", height = "600px")
				       )
				     ),
				     
				     fluidRow(
				     h4("PieChart & ScatterPlot", align="center"),
				       column(6,
				       	 plotOutput("pieChart", height = "600px")
				       ),
				       column(6,
				       	plotOutput("scatter", height = "600px")
				       )
				     ), 
				      fluidRow( 
				      h4("---------------", align="center"),
				      h4("ROI Data", align="center"),
				      h4("---------------", align="center"),
				       column(6,
				 	DT::dataTableOutput('ex1')
				       )
		 		 )
                )   
          	
    )
  )
)

# Define server logic required to draw a bar plot ----
server <- function(input, output) {
  
   	
  	output$distPlot <- renderPlot({  
  	if (input$project == "PDAR")
	    	{
	    		sheetId = 2
	    	}	
	    	else if (input$project == "NGM")
	    	{
	    		sheetId = 3
	    	}
	    	else if (input$project == "LW")
	  	{
	  	  	sheetId = 4
	    	}
	    	else if (input$project == "AFT")
	  	{
	  	  	sheetId = 5
	    	}
	    	else if (input$project == "GRADS")
	  	{
	  	  	sheetId = 6
	    	}
	    	else if (input$project == "EDCDM")
	  	{
	  	  	sheetId = 7
	  	  	
	    	}
	    	else if (input$project == "ESS")
	  	{
	  	  	sheetId = 8
	    	}
	    	else if (input$project == "GRADM")
	  	{
	  	  	sheetId = 9
	    	}
	    	else if (input$project == "SAA")
	  	  	{
	  	  	sheetId = 10
	    	}
	    	
	    	if (input$All == TRUE)
	    	{
	    		sheetId = 13
	    	}	
   	data <- read_excel ("EPT_QE_Dashboard.xls", sheetId) 
  	
   	i = 1
   	d<-c()
   	
   	for (amt in head(data$Savings, input$Quarter * 5)){
		if (amt < 0) {
			d[i] = 2}
		else 
			{d[i] = 4}
   		i=i+1
   	}
   	
   	if (min(head(data$Savings,input$Quarter * 5)) < 0)
   	{
   		minRange = 1.3*min(head(data$Savings,input$Quarter * 5))
   	} else
   	{
   		minRange = min(head(data$Savings,input$Quarter * 5))
   	}	
   	#ylim <- c(0, 4000)
   	xx <- barplot(head(data$Savings,input$Quarter * 5),xlab='Releases', ylab="Savings $", col= c(d),
   	ylim = range (0,1.3*max(head(data$Savings,input$Quarter * 5)))
   	
   	)
   	text(x = xx, y = head(data$Savings,input$Quarter * 5), label = head(data$Savings,input$Quarter * 5),  pos = 3, col = "black")
	
  })
  
  output$barPlot <- renderPlot({ 
  if (input$project == "PDAR")
  	    	{
  	    		sheetId = 2
  	    	}	
  	    	else if (input$project == "NGM")
  	    	{
  	    		sheetId = 3
  	    	}
  	    	else if (input$project == "LW")
  	  	{
  	  	  	sheetId = 4
  	    	}
  	    	else if (input$project == "AFT")
  	  	{
  	  	  	sheetId = 5
  	    	}
  	    	else if (input$project == "GRADS")
  	  	{
  	  	  	sheetId = 6
  	    	}
  	    	else if (input$project == "EDCDM")
  	  	{
  	  	  	sheetId = 7
  	  	  	
  	    	}
  	    	else if (input$project == "ESS")
  	  	{
  	  	  	sheetId = 8
  	    	}
  	    	else if (input$project == "GRADM")
  	  	{
  	  	  	sheetId = 9
  	    	}
  	    	else if (input$project == "SAA")
  	  	  	{
  	  	  	sheetId = 10
  	    	}
  	    	
  	    	if (input$All == TRUE)
  	    	{
  	    		sheetId = 13
  	    	}	
   	data <- read_excel ("EPT_QE_Dashboard.xls", sheetId) 
  
        plot(head(data$ManualCost,input$Quarter * 5), type="o", col="blue",xlab='Releases', ylab="Cost $")
        lines(head(data$AutomationCost,input$Quarter * 5), type="o", col="red")
        legend("topleft", legend=c("Automation", "Manual"), col=c("red", "blue"), lty=1:2, cex=0.8)
  
  })  
  
  output$pieChart <- renderPlot({ 
  	data <- read_excel ("EPT_QE_Dashboard.xls", 14)
  	labels <- data$Application
  	pie (data$Savings, labels, main="Savings Distribution")
  })	
  output$scatter <- renderPlot({ 
  	data <- read_excel ("EPT_QE_Dashboard.xls", 14) 
  	scatterplot3d (data$Coverage,data$SavingsPercent,pch=16, highlight.3d=TRUE,type="h", main="3D Scatterplot",xlab='Coverage', ylab="Savings %")	
  	#plot3d (data$Coverage,data$SavingsPercent,pch=16, highlight.3d=TRUE,type="h", main="3D Scatterplot")	
  
  })
  
  output$ex1 <- DT::renderDataTable(
  
  {  
    	if (input$project == "PDAR")
  	    	{
  	    		sheetId = 2
  	    	}	
  	    	else if (input$project == "NGM")
  	    	{
  	    		sheetId = 3
  	    	}
  	    	else if (input$project == "LW")
  	  	{
  	  	  	sheetId = 4
  	    	}
  	    	else if (input$project == "AFT")
  	  	{
  	  	  	sheetId = 5
  	    	}
  	    	else if (input$project == "GRADS")
  	  	{
  	  	  	sheetId = 6
  	    	}
  	    	else if (input$project == "EDCDM")
  	  	{
  	  	  	sheetId = 7
  	  	  	
  	    	}
  	    	else if (input$project == "ESS")
  	  	{
  	  	  	sheetId = 8
  	    	}
  	    	else if (input$project == "GRADM")
  	  	{
  	  	  	sheetId = 9
  	    	}
  	    	else if (input$project == "SAA")
  	  	  	{
  	  	  	sheetId = 10
  	    	}
  	    	
  	    	if (input$All == TRUE)
  	    	{
  	    		sheetId = 13
  	    	}	
   	data <- read_excel ("EPT_QE_Dashboard.xls", sheetId) 
  		    DT::datatable(data, options = list(pageLength = 15))
  	})
   
}

# Create Shiny app ----
shinyApp(ui = ui, server = server)
