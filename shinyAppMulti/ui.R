library(shiny) 
library(shinyhelper) 
library(data.table) 
library(Matrix) 
library(DT) 
library(magrittr) 
Human__8_12_PCW_conf = readRDS("Human__8_12_PCW_conf.rds")
Human__8_12_PCW_def  = readRDS("Human__8_12_PCW_def.rds")



Macaque__7_8_PCW_conf = readRDS("Macaque__7_8_PCW_conf.rds")
Macaque__7_8_PCW_def  = readRDS("Macaque__7_8_PCW_def.rds")



Mouse__E14.5_E16.5_conf = readRDS("Mouse__E14.5_E16.5_conf.rds")
Mouse__E14.5_E16.5_def  = readRDS("Mouse__E14.5_E16.5_def.rds")



### Start server code 
shinyUI(fluidPage( 
### HTML formatting of error messages 
 
tags$head(tags$style(HTML(".shiny-output-error-validation {color: red; font-weight: bold;}"))), 
list(tags$style(HTML(".navbar-default .navbar-nav { font-weight: bold; font-size: 16px; }"))), 
 
   
### Page title 
titlePanel("Formation and evolution of endothelial organotypicity"),  
navbarPage( 
  NULL,  
 navbarMenu("Human (8-12 PCW)",### Tab1.a1: cellInfo vs geneExpr on dimRed 
  tabPanel( 
    HTML("CellInfo vs GeneExpr"), 
    h4("Cell information vs gene expression on reduced dimensions"), 
    "In this tab, users can visualise both cell information and gene ",  
    "expression side-by-side on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Human__8_12_PCW_a1drX", "X-axis:", choices = Human__8_12_PCW_conf[dimred == TRUE]$UI, 
                           selected = Human__8_12_PCW_def$dimred[1]), 
            selectInput("Human__8_12_PCW_a1drY", "Y-axis:", choices = Human__8_12_PCW_conf[dimred == TRUE]$UI, 
                        selected = Human__8_12_PCW_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Human__8_12_PCW_a1togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_a1togL % 2 == 1", 
          selectInput("Human__8_12_PCW_a1sub1", "Cell information to subset:", 
                      choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                      selected = Human__8_12_PCW_def$grp1), 
          uiOutput("Human__8_12_PCW_a1sub1.ui"), 
          actionButton("Human__8_12_PCW_a1sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Human__8_12_PCW_a1sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Human__8_12_PCW_a1tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_a1tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Human__8_12_PCW_a1siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Human__8_12_PCW_a1psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Human__8_12_PCW_a1fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Human__8_12_PCW_a1asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Human__8_12_PCW_a1txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Cell information"), 
        fluidRow( 
          column( 
            6, selectInput("Human__8_12_PCW_a1inp1", "Cell information:", 
                           choices = Human__8_12_PCW_conf$UI, 
                           selected = Human__8_12_PCW_def$meta1) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Human__8_12_PCW_a1tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Human__8_12_PCW_a1tog1 % 2 == 1", 
              radioButtons("Human__8_12_PCW_a1col1", "Colour (Continuous data):", 
                           choices = c("White-Red","Blue-Yellow-Red","Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Human__8_12_PCW_a1ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Human__8_12_PCW_a1lab1", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Human__8_12_PCW_a1oup1.ui"))), 
        downloadButton("Human__8_12_PCW_a1oup1.pdf", "Download PDF"), 
        downloadButton("Human__8_12_PCW_a1oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a1oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a1oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)), br(), 
        actionButton("Human__8_12_PCW_a1tog9", "Toggle to show cell numbers / statistics"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_a1tog9 % 2 == 1", 
          h4("Cell numbers / statistics"), 
          radioButtons("Human__8_12_PCW_a1splt", "Split continuous cell info into:", 
                       choices = c("Quartile", "Decile"), 
                       selected = "Decile", inline = TRUE), 
          dataTableOutput("Human__8_12_PCW_a1.dt") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, h4("Gene expression"), 
        fluidRow( 
          column( 
            6, selectInput("Human__8_12_PCW_a1inp2", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Human__8_12_PCW_a1tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Human__8_12_PCW_a1tog2 % 2 == 1", 
              radioButtons("Human__8_12_PCW_a1col2", "Colour:", 
                           choices = c("White-Red","Blue-Yellow-Red","Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Human__8_12_PCW_a1ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ) , 
        fluidRow(column(12, uiOutput("Human__8_12_PCW_a1oup2.ui"))), 
        downloadButton("Human__8_12_PCW_a1oup2.pdf", "Download PDF"), 
        downloadButton("Human__8_12_PCW_a1oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a1oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a1oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
 
  ### Tab1.a2: cellInfo vs cellInfo on dimRed 
  tabPanel( 
    HTML("CellInfo vs CellInfo"), 
    h4("Cell information vs cell information on dimension reduction"), 
    "In this tab, users can visualise two cell informations side-by-side ", 
    "on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Human__8_12_PCW_a2drX", "X-axis:", choices = Human__8_12_PCW_conf[dimred == TRUE]$UI, 
                           selected = Human__8_12_PCW_def$dimred[1]), 
            selectInput("Human__8_12_PCW_a2drY", "Y-axis:", choices = Human__8_12_PCW_conf[dimred == TRUE]$UI, 
                        selected = Human__8_12_PCW_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Human__8_12_PCW_a2togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_a2togL % 2 == 1", 
          selectInput("Human__8_12_PCW_a2sub1", "Cell information to subset:", 
                      choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                      selected = Human__8_12_PCW_def$grp1), 
          uiOutput("Human__8_12_PCW_a2sub1.ui"), 
          actionButton("Human__8_12_PCW_a2sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Human__8_12_PCW_a2sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Human__8_12_PCW_a2tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_a2tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Human__8_12_PCW_a2siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Human__8_12_PCW_a2psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Human__8_12_PCW_a2fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Human__8_12_PCW_a2asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Human__8_12_PCW_a2txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Cell information 1"), 
        fluidRow( 
          column( 
            6, selectInput("Human__8_12_PCW_a2inp1", "Cell information:", 
                           choices = Human__8_12_PCW_conf$UI, 
                           selected = Human__8_12_PCW_def$meta1) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Human__8_12_PCW_a2tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Human__8_12_PCW_a2tog1 % 2 == 1", 
              radioButtons("Human__8_12_PCW_a2col1", "Colour (Continuous data):", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Human__8_12_PCW_a2ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Human__8_12_PCW_a2lab1", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Human__8_12_PCW_a2oup1.ui"))), 
        downloadButton("Human__8_12_PCW_a2oup1.pdf", "Download PDF"), 
        downloadButton("Human__8_12_PCW_a2oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a2oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a2oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      ), # End of column (6 space) 
      column( 
        6, h4("Cell information 2"), 
        fluidRow( 
          column( 
            6, selectInput("Human__8_12_PCW_a2inp2", "Cell information:", 
                           choices = Human__8_12_PCW_conf$UI, 
                           selected = Human__8_12_PCW_def$meta2) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Human__8_12_PCW_a2tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Human__8_12_PCW_a2tog2 % 2 == 1", 
              radioButtons("Human__8_12_PCW_a2col2", "Colour (Continuous data):", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Human__8_12_PCW_a2ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Human__8_12_PCW_a2lab2", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Human__8_12_PCW_a2oup2.ui"))), 
        downloadButton("Human__8_12_PCW_a2oup2.pdf", "Download PDF"), 
        downloadButton("Human__8_12_PCW_a2oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a2oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a2oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
   
  ### Tab1.a3: geneExpr vs geneExpr on dimRed 
  tabPanel( 
    HTML("GeneExpr vs GeneExpr"), 
    h4("Gene expression vs gene expression on dimension reduction"), 
    "In this tab, users can visualise two gene expressions side-by-side ", 
    "on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Human__8_12_PCW_a3drX", "X-axis:", choices = Human__8_12_PCW_conf[dimred == TRUE]$UI, 
                           selected = Human__8_12_PCW_def$dimred[1]), 
            selectInput("Human__8_12_PCW_a3drY", "Y-axis:", choices = Human__8_12_PCW_conf[dimred == TRUE]$UI, 
                        selected = Human__8_12_PCW_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Human__8_12_PCW_a3togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_a3togL % 2 == 1", 
          selectInput("Human__8_12_PCW_a3sub1", "Cell information to subset:", 
                      choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                      selected = Human__8_12_PCW_def$grp1), 
          uiOutput("Human__8_12_PCW_a3sub1.ui"), 
          actionButton("Human__8_12_PCW_a3sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Human__8_12_PCW_a3sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Human__8_12_PCW_a3tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_a3tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Human__8_12_PCW_a3siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Human__8_12_PCW_a3psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Human__8_12_PCW_a3fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Human__8_12_PCW_a3asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Human__8_12_PCW_a3txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Gene expression 1"), 
        fluidRow( 
          column( 
            6, selectInput("Human__8_12_PCW_a3inp1", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Human__8_12_PCW_a3tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Human__8_12_PCW_a3tog1 % 2 == 1", 
              radioButtons("Human__8_12_PCW_a3col1", "Colour:", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Human__8_12_PCW_a3ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Human__8_12_PCW_a3oup1.ui"))), 
        downloadButton("Human__8_12_PCW_a3oup1.pdf", "Download PDF"), 
        downloadButton("Human__8_12_PCW_a3oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a3oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a3oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      ), # End of column (6 space) 
      column( 
        6, h4("Gene expression 2"), 
        fluidRow( 
          column( 
            6, selectInput("Human__8_12_PCW_a3inp2", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Human__8_12_PCW_a3tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Human__8_12_PCW_a3tog2 % 2 == 1", 
              radioButtons("Human__8_12_PCW_a3col2", "Colour:", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Human__8_12_PCW_a3ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Human__8_12_PCW_a3oup2.ui"))), 
        downloadButton("Human__8_12_PCW_a3oup2.pdf", "Download PDF"), 
        downloadButton("Human__8_12_PCW_a3oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a3oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Human__8_12_PCW_a3oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
 
 ### Tab1.b2: Gene coexpression plot 
 tabPanel( 
   HTML("Gene coexpression"), 
   h4("Coexpression of two genes on reduced dimensions"), 
   "In this tab, users can visualise the coexpression of two genes ", 
   "on low-dimensional representions.", 
   br(),br(), 
   fluidRow( 
     column( 
       3, h4("Dimension Reduction"), 
       fluidRow( 
         column( 
           12, selectInput("Human__8_12_PCW_b2drX", "X-axis:", choices = Human__8_12_PCW_conf[dimred == TRUE]$UI, 
                           selected = Human__8_12_PCW_def$dimred[1]), 
           selectInput("Human__8_12_PCW_b2drY", "Y-axis:", choices = Human__8_12_PCW_conf[dimred == TRUE]$UI, 
                       selected = Human__8_12_PCW_def$dimred[2])) 
       ) 
     ), # End of column (6 space) 
     column( 
       3, actionButton("Human__8_12_PCW_b2togL", "Toggle to subset cells"), 
       conditionalPanel( 
         condition = "input.Human__8_12_PCW_b2togL % 2 == 1", 
         selectInput("Human__8_12_PCW_b2sub1", "Cell information to subset:", 
                     choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                    selected = Human__8_12_PCW_def$grp1), 
         uiOutput("Human__8_12_PCW_b2sub1.ui"), 
         actionButton("Human__8_12_PCW_b2sub1all", "Select all groups", class = "btn btn-primary"), 
         actionButton("Human__8_12_PCW_b2sub1non", "Deselect all groups", class = "btn btn-primary") 
       ) 
     ), # End of column (6 space) 
     column( 
       6, actionButton("Human__8_12_PCW_b2tog0", "Toggle graphics controls"), 
       conditionalPanel( 
         condition = "input.Human__8_12_PCW_b2tog0 % 2 == 1", 
         fluidRow( 
           column( 
             6, sliderInput("Human__8_12_PCW_b2siz", "Point size:", 
                            min = 0, max = 4, value = 1.25, step = 0.25), 
             radioButtons("Human__8_12_PCW_b2psz", "Plot size:", 
                          choices = c("Small", "Medium", "Large"), 
                          selected = "Medium", inline = TRUE), 
             radioButtons("Human__8_12_PCW_b2fsz", "Font size:", 
                          choices = c("Small", "Medium", "Large"), 
                          selected = "Medium", inline = TRUE) 
           ), 
           column( 
             6, radioButtons("Human__8_12_PCW_b2asp", "Aspect ratio:", 
                             choices = c("Square", "Fixed", "Free"), 
                             selected = "Square", inline = TRUE), 
             checkboxInput("Human__8_12_PCW_b2txt", "Show axis text", value = FALSE) 
           ) 
         ) 
       ) 
     )  # End of column (6 space) 
   ),   # End of fluidRow (4 space) 
   fluidRow( 
     column( 
       3, style="border-right: 2px solid black", h4("Gene Expression"), 
       selectInput("Human__8_12_PCW_b2inp1", "Gene 1:", choices=NULL) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
               title = "Gene expression to colour cells by", 
               content = c("Select gene to colour cells by gene expression", 
                          paste0("- Gene expression are coloured in a ", 
                                 "White-Red colour scheme which can be ", 
                                 "changed in the plot controls"))), 
       selectInput("Human__8_12_PCW_b2inp2", "Gene 2:", choices=NULL) %>% 
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Gene expression to colour cells by", 
                content = c("Select gene to colour cells by gene expression", 
                            paste0("- Gene expression are coloured in a ", 
                                   "White-Blue colour scheme which can be ", 
                                   "changed in the plot controls"))), 
       actionButton("Human__8_12_PCW_b2tog1", "Toggle plot controls"), 
       conditionalPanel( 
         condition = "input.Human__8_12_PCW_b2tog1 % 2 == 1", 
         radioButtons("Human__8_12_PCW_b2col1", "Colour:", 
                      choices = c("Red (Gene1); Blue (Gene2)", 
                                  "Orange (Gene1); Blue (Gene2)", 
                                  "Red (Gene1); Green (Gene2)", 
                                  "Green (Gene1); Blue (Gene2)"), 
                      selected = "Red (Gene1); Blue (Gene2)"), 
         radioButtons("Human__8_12_PCW_b2ord1", "Plot order:", 
                      choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                      selected = "Max-1st", inline = TRUE) 
       ) 
     ), # End of column (6 space) 
     column( 
       6, style="border-right: 2px solid black", 
       uiOutput("Human__8_12_PCW_b2oup1.ui"), 
       downloadButton("Human__8_12_PCW_b2oup1.pdf", "Download PDF"), 
       downloadButton("Human__8_12_PCW_b2oup1.png", "Download PNG"), br(), 
       div(style="display:inline-block", 
           numericInput("Human__8_12_PCW_b2oup1.h", "PDF / PNG height:", width = "138px", 
                        min = 4, max = 20, value = 8, step = 0.5)), 
       div(style="display:inline-block", 
           numericInput("Human__8_12_PCW_b2oup1.w", "PDF / PNG width:", width = "138px", 
                        min = 4, max = 20, value = 10, step = 0.5)) 
     ), # End of column (6 space) 
     column( 
       3, uiOutput("Human__8_12_PCW_b2oup2.ui"), 
       downloadButton("Human__8_12_PCW_b2oup2.pdf", "Download PDF"), 
       downloadButton("Human__8_12_PCW_b2oup2.png", "Download PNG"), 
       br(), h4("Cell numbers"), 
       dataTableOutput("Human__8_12_PCW_b2.dt") 
     )  # End of column (6 space) 
   )    # End of fluidRow (4 space) 
 ),     # End of tab (2 space) 
 
 ### Tab1.c1: violinplot / boxplot 
 tabPanel( 
    HTML("Violinplot / Boxplot"),  
   h4("Cell information / gene expression violin plot / box plot"), 
   "In this tab, users can visualise the gene expression or continuous cell information ",  
   "(e.g. Number of UMIs / module score) across groups of cells (e.g. libary / clusters).", 
   br(),br(), 
   fluidRow( 
     column( 
       3, style="border-right: 2px solid black", 
       selectInput("Human__8_12_PCW_c1inp1", "Cell information (X-axis):", 
                   choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                   selected = Human__8_12_PCW_def$grp1) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Cell information to group cells by",  
                content = c("Select categorical cell information to group cells by",  
                            "- Single cells are grouped by this categorical covariate",  
                            "- Plotted as the X-axis of the violin plot / box plot")),  
       selectInput("Human__8_12_PCW_c1inp2", "Cell Info / Gene name (Y-axis):", choices=NULL) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Cell Info / Gene to plot", 
                content = c("Select cell info / gene to plot on Y-axis", 
                            "- Can be continuous cell information (e.g. nUMIs / scores)", 
                            "- Can also be gene expression")), 
       radioButtons("Human__8_12_PCW_c1typ", "Plot type:", 
                    choices = c("violin", "boxplot"), 
                    selected = "violin", inline = TRUE), 
       checkboxInput("Human__8_12_PCW_c1pts", "Show data points", value = FALSE), 
       actionButton("Human__8_12_PCW_c1togL", "Toggle to subset cells"), 
       conditionalPanel( 
         condition = "input.Human__8_12_PCW_c1togL % 2 == 1", 
         selectInput("Human__8_12_PCW_c1sub1", "Cell information to subset:", 
                     choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                     selected = Human__8_12_PCW_def$grp1), 
         uiOutput("Human__8_12_PCW_c1sub1.ui"), 
         actionButton("Human__8_12_PCW_c1sub1all", "Select all groups", class = "btn btn-primary"), 
         actionButton("Human__8_12_PCW_c1sub1non", "Deselect all groups", class = "btn btn-primary") 
       ), br(), br(), 
       actionButton("Human__8_12_PCW_c1tog", "Toggle graphics controls"), 
       conditionalPanel( 
         condition = "input.Human__8_12_PCW_c1tog % 2 == 1", 
         sliderInput("Human__8_12_PCW_c1siz", "Data point size:",  
                     min = 0, max = 4, value = 1.25, step = 0.25),  
         radioButtons("Human__8_12_PCW_c1psz", "Plot size:", 
                      choices = c("Small", "Medium", "Large"), 
                      selected = "Medium", inline = TRUE), 
         radioButtons("Human__8_12_PCW_c1fsz", "Font size:", 
                      choices = c("Small", "Medium", "Large"), 
                      selected = "Medium", inline = TRUE)) 
     ), # End of column (6 space) 
     column(9, uiOutput("Human__8_12_PCW_c1oup.ui"),  
            downloadButton("Human__8_12_PCW_c1oup.pdf", "Download PDF"),  
            downloadButton("Human__8_12_PCW_c1oup.png", "Download PNG"), br(), 
            div(style="display:inline-block", 
                numericInput("Human__8_12_PCW_c1oup.h", "PDF / PNG height:", width = "138px", 
                             min = 4, max = 20, value = 8, step = 0.5)), 
            div(style="display:inline-block", 
                numericInput("Human__8_12_PCW_c1oup.w", "PDF / PNG width:", width = "138px", 
                             min = 4, max = 20, value = 10, step = 0.5)) 
     )  # End of column (6 space) 
   )    # End of fluidRow (4 space) 
 ),     # End of tab (2 space) 
 
### Tab1.c2: Proportion plot 
tabPanel( 
  HTML("Proportion plot"), 
  h4("Proportion / cell numbers across different cell information"), 
  "In this tab, users can visualise the composition of single cells based on one discrete ", 
  "cell information across another discrete cell information. ",  
  "Usage examples include the library or cellcycle composition across clusters.", 
  br(),br(), 
  fluidRow( 
    column( 
      3, style="border-right: 2px solid black", 
      selectInput("Human__8_12_PCW_c2inp1", "Cell information to plot (X-axis):", 
                  choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                  selected = Human__8_12_PCW_def$grp2) %>%  
        helper(type = "inline", size = "m", fade = TRUE, 
               title = "Cell information to plot cells by",  
               content = c("Select categorical cell information to plot cells by", 
                           "- Plotted as the X-axis of the proportion plot")), 
      selectInput("Human__8_12_PCW_c2inp2", "Cell information to group / colour by:", 
                  choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                  selected = Human__8_12_PCW_def$grp1) %>%  
        helper(type = "inline", size = "m", fade = TRUE, 
               title = "Cell information to group / colour cells by", 
               content = c("Select categorical cell information to group / colour cells by", 
                           "- Proportion / cell numbers are shown in different colours")), 
      radioButtons("Human__8_12_PCW_c2typ", "Plot value:", 
                   choices = c("Proportion", "CellNumbers"), 
                   selected = "Proportion", inline = TRUE), 
      checkboxInput("Human__8_12_PCW_c2flp", "Flip X/Y", value = FALSE), 
      actionButton("Human__8_12_PCW_c2togL", "Toggle to subset cells"), 
      conditionalPanel( 
        condition = "input.Human__8_12_PCW_c2togL % 2 == 1", 
        selectInput("Human__8_12_PCW_c2sub1", "Cell information to subset:", 
                    choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                    selected = Human__8_12_PCW_def$grp1), 
        uiOutput("Human__8_12_PCW_c2sub1.ui"), 
        actionButton("Human__8_12_PCW_c2sub1all", "Select all groups", class = "btn btn-primary"), 
        actionButton("Human__8_12_PCW_c2sub1non", "Deselect all groups", class = "btn btn-primary") 
      ), br(), br(), 
      actionButton("Human__8_12_PCW_c2tog", "Toggle graphics controls"), 
      conditionalPanel( 
        condition = "input.Human__8_12_PCW_c2tog % 2 == 1", 
        radioButtons("Human__8_12_PCW_c2psz", "Plot size:", 
                     choices = c("Small", "Medium", "Large"), 
                     selected = "Medium", inline = TRUE), 
        radioButtons("Human__8_12_PCW_c2fsz", "Font size:", 
                     choices = c("Small", "Medium", "Large"), 
                     selected = "Medium", inline = TRUE)) 
    ), # End of column (6 space) 
    column(9, uiOutput("Human__8_12_PCW_c2oup.ui"),  
           downloadButton("Human__8_12_PCW_c2oup.pdf", "Download PDF"),  
           downloadButton("Human__8_12_PCW_c2oup.png", "Download PNG"), br(), 
           div(style="display:inline-block", 
               numericInput("Human__8_12_PCW_c2oup.h", "PDF / PNG height:", width = "138px", 
                            min = 4, max = 20, value = 8, step = 0.5)), 
           div(style="display:inline-block", 
               numericInput("Human__8_12_PCW_c2oup.w", "PDF / PNG width:", width = "138px", 
                            min = 4, max = 20, value = 10, step = 0.5)) 
    )  # End of column (6 space) 
  )    # End of fluidRow (4 space) 
),     # End of tab (2 space) 
 
  ### Tab1.d1: Multiple gene expr 
  tabPanel( 
    HTML("Bubbleplot / Heatmap"), 
    h4("Gene expression bubbleplot / heatmap"), 
    "In this tab, users can visualise the gene expression patterns of ", 
    "multiple genes grouped by categorical cell information (e.g. library / cluster).", br(), 
    "The normalised expression are averaged, log-transformed and then plotted.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, style="border-right: 2px solid black", 
        textAreaInput("Human__8_12_PCW_d1inp", HTML("List of gene names <br /> 
                                          (Max 50 genes, separated <br /> 
                                           by , or ; or newline):"), 
                      height = "200px", 
                      value = paste0(Human__8_12_PCW_def$genes, collapse = ", ")) %>% 
          helper(type = "inline", size = "m", fade = TRUE, 
                 title = "List of genes to plot on bubbleplot / heatmap", 
                 content = c("Input genes to plot", 
                             "- Maximum 50 genes (due to ploting space limitations)", 
                             "- Genes should be separated by comma, semicolon or newline")), 
        selectInput("Human__8_12_PCW_d1grp", "Group by:", 
                    choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                    selected = Human__8_12_PCW_conf[grp == TRUE]$UI[1]) %>% 
          helper(type = "inline", size = "m", fade = TRUE, 
                 title = "Cell information to group cells by", 
                 content = c("Select categorical cell information to group cells by", 
                             "- Single cells are grouped by this categorical covariate", 
                             "- Plotted as the X-axis of the bubbleplot / heatmap")), 
        radioButtons("Human__8_12_PCW_d1plt", "Plot type:", 
                     choices = c("Bubbleplot", "Heatmap"), 
                     selected = "Bubbleplot", inline = TRUE), 
        checkboxInput("Human__8_12_PCW_d1scl", "Scale gene expression", value = TRUE), 
        checkboxInput("Human__8_12_PCW_d1row", "Cluster rows (genes)", value = TRUE), 
        checkboxInput("Human__8_12_PCW_d1col", "Cluster columns (samples)", value = FALSE), 
        br(), 
        actionButton("Human__8_12_PCW_d1togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_d1togL % 2 == 1", 
          selectInput("Human__8_12_PCW_d1sub1", "Cell information to subset:", 
                      choices = Human__8_12_PCW_conf[grp == TRUE]$UI, 
                      selected = Human__8_12_PCW_def$grp1), 
          uiOutput("Human__8_12_PCW_d1sub1.ui"), 
          actionButton("Human__8_12_PCW_d1sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Human__8_12_PCW_d1sub1non", "Deselect all groups", class = "btn btn-primary") 
        ), br(), br(), 
        actionButton("Human__8_12_PCW_d1tog", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Human__8_12_PCW_d1tog % 2 == 1", 
          radioButtons("Human__8_12_PCW_d1cols", "Colour scheme:", 
                       choices = c("White-Red", "Blue-Yellow-Red", 
                                   "Yellow-Green-Purple"), 
                       selected = "Blue-Yellow-Red"), 
          radioButtons("Human__8_12_PCW_d1psz", "Plot size:", 
                       choices = c("Small", "Medium", "Large"), 
                       selected = "Medium", inline = TRUE), 
          radioButtons("Human__8_12_PCW_d1fsz", "Font size:", 
                       choices = c("Small", "Medium", "Large"), 
                       selected = "Medium", inline = TRUE)) 
      ), # End of column (6 space) 
      column(9, h4(htmlOutput("Human__8_12_PCW_d1oupTxt")), 
             uiOutput("Human__8_12_PCW_d1oup.ui"), 
             downloadButton("Human__8_12_PCW_d1oup.pdf", "Download PDF"), 
             downloadButton("Human__8_12_PCW_d1oup.png", "Download PNG"), br(), 
             div(style="display:inline-block", 
                 numericInput("Human__8_12_PCW_d1oup.h", "PDF / PNG height:", width = "138px", 
                              min = 4, max = 20, value = 10, step = 0.5)), 
             div(style="display:inline-block", 
                 numericInput("Human__8_12_PCW_d1oup.w", "PDF / PNG width:", width = "138px", 
                              min = 4, max = 20, value = 10, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  )      # End of tab (2 space) 
   ), 

navbarMenu("Macaque (7-8 PCW)",### Tab1.a1: cellInfo vs geneExpr on dimRed 
  tabPanel( 
    HTML("CellInfo vs GeneExpr"), 
    h4("Cell information vs gene expression on reduced dimensions"), 
    "In this tab, users can visualise both cell information and gene ",  
    "expression side-by-side on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Macaque__7_8_PCW_a1drX", "X-axis:", choices = Macaque__7_8_PCW_conf[dimred == TRUE]$UI, 
                           selected = Macaque__7_8_PCW_def$dimred[1]), 
            selectInput("Macaque__7_8_PCW_a1drY", "Y-axis:", choices = Macaque__7_8_PCW_conf[dimred == TRUE]$UI, 
                        selected = Macaque__7_8_PCW_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Macaque__7_8_PCW_a1togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_a1togL % 2 == 1", 
          selectInput("Macaque__7_8_PCW_a1sub1", "Cell information to subset:", 
                      choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                      selected = Macaque__7_8_PCW_def$grp1), 
          uiOutput("Macaque__7_8_PCW_a1sub1.ui"), 
          actionButton("Macaque__7_8_PCW_a1sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Macaque__7_8_PCW_a1sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Macaque__7_8_PCW_a1tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_a1tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Macaque__7_8_PCW_a1siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Macaque__7_8_PCW_a1psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Macaque__7_8_PCW_a1fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Macaque__7_8_PCW_a1asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Macaque__7_8_PCW_a1txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Cell information"), 
        fluidRow( 
          column( 
            6, selectInput("Macaque__7_8_PCW_a1inp1", "Cell information:", 
                           choices = Macaque__7_8_PCW_conf$UI, 
                           selected = Macaque__7_8_PCW_def$meta1) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Macaque__7_8_PCW_a1tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Macaque__7_8_PCW_a1tog1 % 2 == 1", 
              radioButtons("Macaque__7_8_PCW_a1col1", "Colour (Continuous data):", 
                           choices = c("White-Red","Blue-Yellow-Red","Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Macaque__7_8_PCW_a1ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Macaque__7_8_PCW_a1lab1", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Macaque__7_8_PCW_a1oup1.ui"))), 
        downloadButton("Macaque__7_8_PCW_a1oup1.pdf", "Download PDF"), 
        downloadButton("Macaque__7_8_PCW_a1oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a1oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a1oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)), br(), 
        actionButton("Macaque__7_8_PCW_a1tog9", "Toggle to show cell numbers / statistics"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_a1tog9 % 2 == 1", 
          h4("Cell numbers / statistics"), 
          radioButtons("Macaque__7_8_PCW_a1splt", "Split continuous cell info into:", 
                       choices = c("Quartile", "Decile"), 
                       selected = "Decile", inline = TRUE), 
          dataTableOutput("Macaque__7_8_PCW_a1.dt") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, h4("Gene expression"), 
        fluidRow( 
          column( 
            6, selectInput("Macaque__7_8_PCW_a1inp2", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Macaque__7_8_PCW_a1tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Macaque__7_8_PCW_a1tog2 % 2 == 1", 
              radioButtons("Macaque__7_8_PCW_a1col2", "Colour:", 
                           choices = c("White-Red","Blue-Yellow-Red","Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Macaque__7_8_PCW_a1ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ) , 
        fluidRow(column(12, uiOutput("Macaque__7_8_PCW_a1oup2.ui"))), 
        downloadButton("Macaque__7_8_PCW_a1oup2.pdf", "Download PDF"), 
        downloadButton("Macaque__7_8_PCW_a1oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a1oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a1oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
 
  ### Tab1.a2: cellInfo vs cellInfo on dimRed 
  tabPanel( 
    HTML("CellInfo vs CellInfo"), 
    h4("Cell information vs cell information on dimension reduction"), 
    "In this tab, users can visualise two cell informations side-by-side ", 
    "on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Macaque__7_8_PCW_a2drX", "X-axis:", choices = Macaque__7_8_PCW_conf[dimred == TRUE]$UI, 
                           selected = Macaque__7_8_PCW_def$dimred[1]), 
            selectInput("Macaque__7_8_PCW_a2drY", "Y-axis:", choices = Macaque__7_8_PCW_conf[dimred == TRUE]$UI, 
                        selected = Macaque__7_8_PCW_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Macaque__7_8_PCW_a2togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_a2togL % 2 == 1", 
          selectInput("Macaque__7_8_PCW_a2sub1", "Cell information to subset:", 
                      choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                      selected = Macaque__7_8_PCW_def$grp1), 
          uiOutput("Macaque__7_8_PCW_a2sub1.ui"), 
          actionButton("Macaque__7_8_PCW_a2sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Macaque__7_8_PCW_a2sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Macaque__7_8_PCW_a2tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_a2tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Macaque__7_8_PCW_a2siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Macaque__7_8_PCW_a2psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Macaque__7_8_PCW_a2fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Macaque__7_8_PCW_a2asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Macaque__7_8_PCW_a2txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Cell information 1"), 
        fluidRow( 
          column( 
            6, selectInput("Macaque__7_8_PCW_a2inp1", "Cell information:", 
                           choices = Macaque__7_8_PCW_conf$UI, 
                           selected = Macaque__7_8_PCW_def$meta1) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Macaque__7_8_PCW_a2tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Macaque__7_8_PCW_a2tog1 % 2 == 1", 
              radioButtons("Macaque__7_8_PCW_a2col1", "Colour (Continuous data):", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Macaque__7_8_PCW_a2ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Macaque__7_8_PCW_a2lab1", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Macaque__7_8_PCW_a2oup1.ui"))), 
        downloadButton("Macaque__7_8_PCW_a2oup1.pdf", "Download PDF"), 
        downloadButton("Macaque__7_8_PCW_a2oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a2oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a2oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      ), # End of column (6 space) 
      column( 
        6, h4("Cell information 2"), 
        fluidRow( 
          column( 
            6, selectInput("Macaque__7_8_PCW_a2inp2", "Cell information:", 
                           choices = Macaque__7_8_PCW_conf$UI, 
                           selected = Macaque__7_8_PCW_def$meta2) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Macaque__7_8_PCW_a2tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Macaque__7_8_PCW_a2tog2 % 2 == 1", 
              radioButtons("Macaque__7_8_PCW_a2col2", "Colour (Continuous data):", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Macaque__7_8_PCW_a2ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Macaque__7_8_PCW_a2lab2", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Macaque__7_8_PCW_a2oup2.ui"))), 
        downloadButton("Macaque__7_8_PCW_a2oup2.pdf", "Download PDF"), 
        downloadButton("Macaque__7_8_PCW_a2oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a2oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a2oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
   
  ### Tab1.a3: geneExpr vs geneExpr on dimRed 
  tabPanel( 
    HTML("GeneExpr vs GeneExpr"), 
    h4("Gene expression vs gene expression on dimension reduction"), 
    "In this tab, users can visualise two gene expressions side-by-side ", 
    "on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Macaque__7_8_PCW_a3drX", "X-axis:", choices = Macaque__7_8_PCW_conf[dimred == TRUE]$UI, 
                           selected = Macaque__7_8_PCW_def$dimred[1]), 
            selectInput("Macaque__7_8_PCW_a3drY", "Y-axis:", choices = Macaque__7_8_PCW_conf[dimred == TRUE]$UI, 
                        selected = Macaque__7_8_PCW_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Macaque__7_8_PCW_a3togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_a3togL % 2 == 1", 
          selectInput("Macaque__7_8_PCW_a3sub1", "Cell information to subset:", 
                      choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                      selected = Macaque__7_8_PCW_def$grp1), 
          uiOutput("Macaque__7_8_PCW_a3sub1.ui"), 
          actionButton("Macaque__7_8_PCW_a3sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Macaque__7_8_PCW_a3sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Macaque__7_8_PCW_a3tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_a3tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Macaque__7_8_PCW_a3siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Macaque__7_8_PCW_a3psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Macaque__7_8_PCW_a3fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Macaque__7_8_PCW_a3asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Macaque__7_8_PCW_a3txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Gene expression 1"), 
        fluidRow( 
          column( 
            6, selectInput("Macaque__7_8_PCW_a3inp1", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Macaque__7_8_PCW_a3tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Macaque__7_8_PCW_a3tog1 % 2 == 1", 
              radioButtons("Macaque__7_8_PCW_a3col1", "Colour:", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Macaque__7_8_PCW_a3ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Macaque__7_8_PCW_a3oup1.ui"))), 
        downloadButton("Macaque__7_8_PCW_a3oup1.pdf", "Download PDF"), 
        downloadButton("Macaque__7_8_PCW_a3oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a3oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a3oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      ), # End of column (6 space) 
      column( 
        6, h4("Gene expression 2"), 
        fluidRow( 
          column( 
            6, selectInput("Macaque__7_8_PCW_a3inp2", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Macaque__7_8_PCW_a3tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Macaque__7_8_PCW_a3tog2 % 2 == 1", 
              radioButtons("Macaque__7_8_PCW_a3col2", "Colour:", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Macaque__7_8_PCW_a3ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Macaque__7_8_PCW_a3oup2.ui"))), 
        downloadButton("Macaque__7_8_PCW_a3oup2.pdf", "Download PDF"), 
        downloadButton("Macaque__7_8_PCW_a3oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a3oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Macaque__7_8_PCW_a3oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
 
 ### Tab1.b2: Gene coexpression plot 
 tabPanel( 
   HTML("Gene coexpression"), 
   h4("Coexpression of two genes on reduced dimensions"), 
   "In this tab, users can visualise the coexpression of two genes ", 
   "on low-dimensional representions.", 
   br(),br(), 
   fluidRow( 
     column( 
       3, h4("Dimension Reduction"), 
       fluidRow( 
         column( 
           12, selectInput("Macaque__7_8_PCW_b2drX", "X-axis:", choices = Macaque__7_8_PCW_conf[dimred == TRUE]$UI, 
                           selected = Macaque__7_8_PCW_def$dimred[1]), 
           selectInput("Macaque__7_8_PCW_b2drY", "Y-axis:", choices = Macaque__7_8_PCW_conf[dimred == TRUE]$UI, 
                       selected = Macaque__7_8_PCW_def$dimred[2])) 
       ) 
     ), # End of column (6 space) 
     column( 
       3, actionButton("Macaque__7_8_PCW_b2togL", "Toggle to subset cells"), 
       conditionalPanel( 
         condition = "input.Macaque__7_8_PCW_b2togL % 2 == 1", 
         selectInput("Macaque__7_8_PCW_b2sub1", "Cell information to subset:", 
                     choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                    selected = Macaque__7_8_PCW_def$grp1), 
         uiOutput("Macaque__7_8_PCW_b2sub1.ui"), 
         actionButton("Macaque__7_8_PCW_b2sub1all", "Select all groups", class = "btn btn-primary"), 
         actionButton("Macaque__7_8_PCW_b2sub1non", "Deselect all groups", class = "btn btn-primary") 
       ) 
     ), # End of column (6 space) 
     column( 
       6, actionButton("Macaque__7_8_PCW_b2tog0", "Toggle graphics controls"), 
       conditionalPanel( 
         condition = "input.Macaque__7_8_PCW_b2tog0 % 2 == 1", 
         fluidRow( 
           column( 
             6, sliderInput("Macaque__7_8_PCW_b2siz", "Point size:", 
                            min = 0, max = 4, value = 1.25, step = 0.25), 
             radioButtons("Macaque__7_8_PCW_b2psz", "Plot size:", 
                          choices = c("Small", "Medium", "Large"), 
                          selected = "Medium", inline = TRUE), 
             radioButtons("Macaque__7_8_PCW_b2fsz", "Font size:", 
                          choices = c("Small", "Medium", "Large"), 
                          selected = "Medium", inline = TRUE) 
           ), 
           column( 
             6, radioButtons("Macaque__7_8_PCW_b2asp", "Aspect ratio:", 
                             choices = c("Square", "Fixed", "Free"), 
                             selected = "Square", inline = TRUE), 
             checkboxInput("Macaque__7_8_PCW_b2txt", "Show axis text", value = FALSE) 
           ) 
         ) 
       ) 
     )  # End of column (6 space) 
   ),   # End of fluidRow (4 space) 
   fluidRow( 
     column( 
       3, style="border-right: 2px solid black", h4("Gene Expression"), 
       selectInput("Macaque__7_8_PCW_b2inp1", "Gene 1:", choices=NULL) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
               title = "Gene expression to colour cells by", 
               content = c("Select gene to colour cells by gene expression", 
                          paste0("- Gene expression are coloured in a ", 
                                 "White-Red colour scheme which can be ", 
                                 "changed in the plot controls"))), 
       selectInput("Macaque__7_8_PCW_b2inp2", "Gene 2:", choices=NULL) %>% 
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Gene expression to colour cells by", 
                content = c("Select gene to colour cells by gene expression", 
                            paste0("- Gene expression are coloured in a ", 
                                   "White-Blue colour scheme which can be ", 
                                   "changed in the plot controls"))), 
       actionButton("Macaque__7_8_PCW_b2tog1", "Toggle plot controls"), 
       conditionalPanel( 
         condition = "input.Macaque__7_8_PCW_b2tog1 % 2 == 1", 
         radioButtons("Macaque__7_8_PCW_b2col1", "Colour:", 
                      choices = c("Red (Gene1); Blue (Gene2)", 
                                  "Orange (Gene1); Blue (Gene2)", 
                                  "Red (Gene1); Green (Gene2)", 
                                  "Green (Gene1); Blue (Gene2)"), 
                      selected = "Red (Gene1); Blue (Gene2)"), 
         radioButtons("Macaque__7_8_PCW_b2ord1", "Plot order:", 
                      choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                      selected = "Max-1st", inline = TRUE) 
       ) 
     ), # End of column (6 space) 
     column( 
       6, style="border-right: 2px solid black", 
       uiOutput("Macaque__7_8_PCW_b2oup1.ui"), 
       downloadButton("Macaque__7_8_PCW_b2oup1.pdf", "Download PDF"), 
       downloadButton("Macaque__7_8_PCW_b2oup1.png", "Download PNG"), br(), 
       div(style="display:inline-block", 
           numericInput("Macaque__7_8_PCW_b2oup1.h", "PDF / PNG height:", width = "138px", 
                        min = 4, max = 20, value = 8, step = 0.5)), 
       div(style="display:inline-block", 
           numericInput("Macaque__7_8_PCW_b2oup1.w", "PDF / PNG width:", width = "138px", 
                        min = 4, max = 20, value = 10, step = 0.5)) 
     ), # End of column (6 space) 
     column( 
       3, uiOutput("Macaque__7_8_PCW_b2oup2.ui"), 
       downloadButton("Macaque__7_8_PCW_b2oup2.pdf", "Download PDF"), 
       downloadButton("Macaque__7_8_PCW_b2oup2.png", "Download PNG"), 
       br(), h4("Cell numbers"), 
       dataTableOutput("Macaque__7_8_PCW_b2.dt") 
     )  # End of column (6 space) 
   )    # End of fluidRow (4 space) 
 ),     # End of tab (2 space) 
 
 ### Tab1.c1: violinplot / boxplot 
 tabPanel( 
    HTML("Violinplot / Boxplot"),  
   h4("Cell information / gene expression violin plot / box plot"), 
   "In this tab, users can visualise the gene expression or continuous cell information ",  
   "(e.g. Number of UMIs / module score) across groups of cells (e.g. libary / clusters).", 
   br(),br(), 
   fluidRow( 
     column( 
       3, style="border-right: 2px solid black", 
       selectInput("Macaque__7_8_PCW_c1inp1", "Cell information (X-axis):", 
                   choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                   selected = Macaque__7_8_PCW_def$grp1) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Cell information to group cells by",  
                content = c("Select categorical cell information to group cells by",  
                            "- Single cells are grouped by this categorical covariate",  
                            "- Plotted as the X-axis of the violin plot / box plot")),  
       selectInput("Macaque__7_8_PCW_c1inp2", "Cell Info / Gene name (Y-axis):", choices=NULL) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Cell Info / Gene to plot", 
                content = c("Select cell info / gene to plot on Y-axis", 
                            "- Can be continuous cell information (e.g. nUMIs / scores)", 
                            "- Can also be gene expression")), 
       radioButtons("Macaque__7_8_PCW_c1typ", "Plot type:", 
                    choices = c("violin", "boxplot"), 
                    selected = "violin", inline = TRUE), 
       checkboxInput("Macaque__7_8_PCW_c1pts", "Show data points", value = FALSE), 
       actionButton("Macaque__7_8_PCW_c1togL", "Toggle to subset cells"), 
       conditionalPanel( 
         condition = "input.Macaque__7_8_PCW_c1togL % 2 == 1", 
         selectInput("Macaque__7_8_PCW_c1sub1", "Cell information to subset:", 
                     choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                     selected = Macaque__7_8_PCW_def$grp1), 
         uiOutput("Macaque__7_8_PCW_c1sub1.ui"), 
         actionButton("Macaque__7_8_PCW_c1sub1all", "Select all groups", class = "btn btn-primary"), 
         actionButton("Macaque__7_8_PCW_c1sub1non", "Deselect all groups", class = "btn btn-primary") 
       ), br(), br(), 
       actionButton("Macaque__7_8_PCW_c1tog", "Toggle graphics controls"), 
       conditionalPanel( 
         condition = "input.Macaque__7_8_PCW_c1tog % 2 == 1", 
         sliderInput("Macaque__7_8_PCW_c1siz", "Data point size:",  
                     min = 0, max = 4, value = 1.25, step = 0.25),  
         radioButtons("Macaque__7_8_PCW_c1psz", "Plot size:", 
                      choices = c("Small", "Medium", "Large"), 
                      selected = "Medium", inline = TRUE), 
         radioButtons("Macaque__7_8_PCW_c1fsz", "Font size:", 
                      choices = c("Small", "Medium", "Large"), 
                      selected = "Medium", inline = TRUE)) 
     ), # End of column (6 space) 
     column(9, uiOutput("Macaque__7_8_PCW_c1oup.ui"),  
            downloadButton("Macaque__7_8_PCW_c1oup.pdf", "Download PDF"),  
            downloadButton("Macaque__7_8_PCW_c1oup.png", "Download PNG"), br(), 
            div(style="display:inline-block", 
                numericInput("Macaque__7_8_PCW_c1oup.h", "PDF / PNG height:", width = "138px", 
                             min = 4, max = 20, value = 8, step = 0.5)), 
            div(style="display:inline-block", 
                numericInput("Macaque__7_8_PCW_c1oup.w", "PDF / PNG width:", width = "138px", 
                             min = 4, max = 20, value = 10, step = 0.5)) 
     )  # End of column (6 space) 
   )    # End of fluidRow (4 space) 
 ),     # End of tab (2 space) 
 
### Tab1.c2: Proportion plot 
tabPanel( 
  HTML("Proportion plot"), 
  h4("Proportion / cell numbers across different cell information"), 
  "In this tab, users can visualise the composition of single cells based on one discrete ", 
  "cell information across another discrete cell information. ",  
  "Usage examples include the library or cellcycle composition across clusters.", 
  br(),br(), 
  fluidRow( 
    column( 
      3, style="border-right: 2px solid black", 
      selectInput("Macaque__7_8_PCW_c2inp1", "Cell information to plot (X-axis):", 
                  choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                  selected = Macaque__7_8_PCW_def$grp2) %>%  
        helper(type = "inline", size = "m", fade = TRUE, 
               title = "Cell information to plot cells by",  
               content = c("Select categorical cell information to plot cells by", 
                           "- Plotted as the X-axis of the proportion plot")), 
      selectInput("Macaque__7_8_PCW_c2inp2", "Cell information to group / colour by:", 
                  choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                  selected = Macaque__7_8_PCW_def$grp1) %>%  
        helper(type = "inline", size = "m", fade = TRUE, 
               title = "Cell information to group / colour cells by", 
               content = c("Select categorical cell information to group / colour cells by", 
                           "- Proportion / cell numbers are shown in different colours")), 
      radioButtons("Macaque__7_8_PCW_c2typ", "Plot value:", 
                   choices = c("Proportion", "CellNumbers"), 
                   selected = "Proportion", inline = TRUE), 
      checkboxInput("Macaque__7_8_PCW_c2flp", "Flip X/Y", value = FALSE), 
      actionButton("Macaque__7_8_PCW_c2togL", "Toggle to subset cells"), 
      conditionalPanel( 
        condition = "input.Macaque__7_8_PCW_c2togL % 2 == 1", 
        selectInput("Macaque__7_8_PCW_c2sub1", "Cell information to subset:", 
                    choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                    selected = Macaque__7_8_PCW_def$grp1), 
        uiOutput("Macaque__7_8_PCW_c2sub1.ui"), 
        actionButton("Macaque__7_8_PCW_c2sub1all", "Select all groups", class = "btn btn-primary"), 
        actionButton("Macaque__7_8_PCW_c2sub1non", "Deselect all groups", class = "btn btn-primary") 
      ), br(), br(), 
      actionButton("Macaque__7_8_PCW_c2tog", "Toggle graphics controls"), 
      conditionalPanel( 
        condition = "input.Macaque__7_8_PCW_c2tog % 2 == 1", 
        radioButtons("Macaque__7_8_PCW_c2psz", "Plot size:", 
                     choices = c("Small", "Medium", "Large"), 
                     selected = "Medium", inline = TRUE), 
        radioButtons("Macaque__7_8_PCW_c2fsz", "Font size:", 
                     choices = c("Small", "Medium", "Large"), 
                     selected = "Medium", inline = TRUE)) 
    ), # End of column (6 space) 
    column(9, uiOutput("Macaque__7_8_PCW_c2oup.ui"),  
           downloadButton("Macaque__7_8_PCW_c2oup.pdf", "Download PDF"),  
           downloadButton("Macaque__7_8_PCW_c2oup.png", "Download PNG"), br(), 
           div(style="display:inline-block", 
               numericInput("Macaque__7_8_PCW_c2oup.h", "PDF / PNG height:", width = "138px", 
                            min = 4, max = 20, value = 8, step = 0.5)), 
           div(style="display:inline-block", 
               numericInput("Macaque__7_8_PCW_c2oup.w", "PDF / PNG width:", width = "138px", 
                            min = 4, max = 20, value = 10, step = 0.5)) 
    )  # End of column (6 space) 
  )    # End of fluidRow (4 space) 
),     # End of tab (2 space) 
 
  ### Tab1.d1: Multiple gene expr 
  tabPanel( 
    HTML("Bubbleplot / Heatmap"), 
    h4("Gene expression bubbleplot / heatmap"), 
    "In this tab, users can visualise the gene expression patterns of ", 
    "multiple genes grouped by categorical cell information (e.g. library / cluster).", br(), 
    "The normalised expression are averaged, log-transformed and then plotted.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, style="border-right: 2px solid black", 
        textAreaInput("Macaque__7_8_PCW_d1inp", HTML("List of gene names <br /> 
                                          (Max 50 genes, separated <br /> 
                                           by , or ; or newline):"), 
                      height = "200px", 
                      value = paste0(Macaque__7_8_PCW_def$genes, collapse = ", ")) %>% 
          helper(type = "inline", size = "m", fade = TRUE, 
                 title = "List of genes to plot on bubbleplot / heatmap", 
                 content = c("Input genes to plot", 
                             "- Maximum 50 genes (due to ploting space limitations)", 
                             "- Genes should be separated by comma, semicolon or newline")), 
        selectInput("Macaque__7_8_PCW_d1grp", "Group by:", 
                    choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                    selected = Macaque__7_8_PCW_conf[grp == TRUE]$UI[1]) %>% 
          helper(type = "inline", size = "m", fade = TRUE, 
                 title = "Cell information to group cells by", 
                 content = c("Select categorical cell information to group cells by", 
                             "- Single cells are grouped by this categorical covariate", 
                             "- Plotted as the X-axis of the bubbleplot / heatmap")), 
        radioButtons("Macaque__7_8_PCW_d1plt", "Plot type:", 
                     choices = c("Bubbleplot", "Heatmap"), 
                     selected = "Bubbleplot", inline = TRUE), 
        checkboxInput("Macaque__7_8_PCW_d1scl", "Scale gene expression", value = TRUE), 
        checkboxInput("Macaque__7_8_PCW_d1row", "Cluster rows (genes)", value = TRUE), 
        checkboxInput("Macaque__7_8_PCW_d1col", "Cluster columns (samples)", value = FALSE), 
        br(), 
        actionButton("Macaque__7_8_PCW_d1togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_d1togL % 2 == 1", 
          selectInput("Macaque__7_8_PCW_d1sub1", "Cell information to subset:", 
                      choices = Macaque__7_8_PCW_conf[grp == TRUE]$UI, 
                      selected = Macaque__7_8_PCW_def$grp1), 
          uiOutput("Macaque__7_8_PCW_d1sub1.ui"), 
          actionButton("Macaque__7_8_PCW_d1sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Macaque__7_8_PCW_d1sub1non", "Deselect all groups", class = "btn btn-primary") 
        ), br(), br(), 
        actionButton("Macaque__7_8_PCW_d1tog", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Macaque__7_8_PCW_d1tog % 2 == 1", 
          radioButtons("Macaque__7_8_PCW_d1cols", "Colour scheme:", 
                       choices = c("White-Red", "Blue-Yellow-Red", 
                                   "Yellow-Green-Purple"), 
                       selected = "Blue-Yellow-Red"), 
          radioButtons("Macaque__7_8_PCW_d1psz", "Plot size:", 
                       choices = c("Small", "Medium", "Large"), 
                       selected = "Medium", inline = TRUE), 
          radioButtons("Macaque__7_8_PCW_d1fsz", "Font size:", 
                       choices = c("Small", "Medium", "Large"), 
                       selected = "Medium", inline = TRUE)) 
      ), # End of column (6 space) 
      column(9, h4(htmlOutput("Macaque__7_8_PCW_d1oupTxt")), 
             uiOutput("Macaque__7_8_PCW_d1oup.ui"), 
             downloadButton("Macaque__7_8_PCW_d1oup.pdf", "Download PDF"), 
             downloadButton("Macaque__7_8_PCW_d1oup.png", "Download PNG"), br(), 
             div(style="display:inline-block", 
                 numericInput("Macaque__7_8_PCW_d1oup.h", "PDF / PNG height:", width = "138px", 
                              min = 4, max = 20, value = 10, step = 0.5)), 
             div(style="display:inline-block", 
                 numericInput("Macaque__7_8_PCW_d1oup.w", "PDF / PNG width:", width = "138px", 
                              min = 4, max = 20, value = 10, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  )      # End of tab (2 space) 
   ), 

navbarMenu("Mouse (E14.5-E16.5)",### Tab1.a1: cellInfo vs geneExpr on dimRed 
  tabPanel( 
    HTML("CellInfo vs GeneExpr"), 
    h4("Cell information vs gene expression on reduced dimensions"), 
    "In this tab, users can visualise both cell information and gene ",  
    "expression side-by-side on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Mouse__E14.5_E16.5_a1drX", "X-axis:", choices = Mouse__E14.5_E16.5_conf[dimred == TRUE]$UI, 
                           selected = Mouse__E14.5_E16.5_def$dimred[1]), 
            selectInput("Mouse__E14.5_E16.5_a1drY", "Y-axis:", choices = Mouse__E14.5_E16.5_conf[dimred == TRUE]$UI, 
                        selected = Mouse__E14.5_E16.5_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Mouse__E14.5_E16.5_a1togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_a1togL % 2 == 1", 
          selectInput("Mouse__E14.5_E16.5_a1sub1", "Cell information to subset:", 
                      choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                      selected = Mouse__E14.5_E16.5_def$grp1), 
          uiOutput("Mouse__E14.5_E16.5_a1sub1.ui"), 
          actionButton("Mouse__E14.5_E16.5_a1sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Mouse__E14.5_E16.5_a1sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Mouse__E14.5_E16.5_a1tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_a1tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Mouse__E14.5_E16.5_a1siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Mouse__E14.5_E16.5_a1psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Mouse__E14.5_E16.5_a1fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Mouse__E14.5_E16.5_a1asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Mouse__E14.5_E16.5_a1txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Cell information"), 
        fluidRow( 
          column( 
            6, selectInput("Mouse__E14.5_E16.5_a1inp1", "Cell information:", 
                           choices = Mouse__E14.5_E16.5_conf$UI, 
                           selected = Mouse__E14.5_E16.5_def$meta1) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Mouse__E14.5_E16.5_a1tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Mouse__E14.5_E16.5_a1tog1 % 2 == 1", 
              radioButtons("Mouse__E14.5_E16.5_a1col1", "Colour (Continuous data):", 
                           choices = c("White-Red","Blue-Yellow-Red","Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Mouse__E14.5_E16.5_a1ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Mouse__E14.5_E16.5_a1lab1", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Mouse__E14.5_E16.5_a1oup1.ui"))), 
        downloadButton("Mouse__E14.5_E16.5_a1oup1.pdf", "Download PDF"), 
        downloadButton("Mouse__E14.5_E16.5_a1oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a1oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a1oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)), br(), 
        actionButton("Mouse__E14.5_E16.5_a1tog9", "Toggle to show cell numbers / statistics"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_a1tog9 % 2 == 1", 
          h4("Cell numbers / statistics"), 
          radioButtons("Mouse__E14.5_E16.5_a1splt", "Split continuous cell info into:", 
                       choices = c("Quartile", "Decile"), 
                       selected = "Decile", inline = TRUE), 
          dataTableOutput("Mouse__E14.5_E16.5_a1.dt") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, h4("Gene expression"), 
        fluidRow( 
          column( 
            6, selectInput("Mouse__E14.5_E16.5_a1inp2", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Mouse__E14.5_E16.5_a1tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Mouse__E14.5_E16.5_a1tog2 % 2 == 1", 
              radioButtons("Mouse__E14.5_E16.5_a1col2", "Colour:", 
                           choices = c("White-Red","Blue-Yellow-Red","Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Mouse__E14.5_E16.5_a1ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ) , 
        fluidRow(column(12, uiOutput("Mouse__E14.5_E16.5_a1oup2.ui"))), 
        downloadButton("Mouse__E14.5_E16.5_a1oup2.pdf", "Download PDF"), 
        downloadButton("Mouse__E14.5_E16.5_a1oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a1oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a1oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
 
  ### Tab1.a2: cellInfo vs cellInfo on dimRed 
  tabPanel( 
    HTML("CellInfo vs CellInfo"), 
    h4("Cell information vs cell information on dimension reduction"), 
    "In this tab, users can visualise two cell informations side-by-side ", 
    "on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Mouse__E14.5_E16.5_a2drX", "X-axis:", choices = Mouse__E14.5_E16.5_conf[dimred == TRUE]$UI, 
                           selected = Mouse__E14.5_E16.5_def$dimred[1]), 
            selectInput("Mouse__E14.5_E16.5_a2drY", "Y-axis:", choices = Mouse__E14.5_E16.5_conf[dimred == TRUE]$UI, 
                        selected = Mouse__E14.5_E16.5_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Mouse__E14.5_E16.5_a2togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_a2togL % 2 == 1", 
          selectInput("Mouse__E14.5_E16.5_a2sub1", "Cell information to subset:", 
                      choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                      selected = Mouse__E14.5_E16.5_def$grp1), 
          uiOutput("Mouse__E14.5_E16.5_a2sub1.ui"), 
          actionButton("Mouse__E14.5_E16.5_a2sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Mouse__E14.5_E16.5_a2sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Mouse__E14.5_E16.5_a2tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_a2tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Mouse__E14.5_E16.5_a2siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Mouse__E14.5_E16.5_a2psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Mouse__E14.5_E16.5_a2fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Mouse__E14.5_E16.5_a2asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Mouse__E14.5_E16.5_a2txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Cell information 1"), 
        fluidRow( 
          column( 
            6, selectInput("Mouse__E14.5_E16.5_a2inp1", "Cell information:", 
                           choices = Mouse__E14.5_E16.5_conf$UI, 
                           selected = Mouse__E14.5_E16.5_def$meta1) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Mouse__E14.5_E16.5_a2tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Mouse__E14.5_E16.5_a2tog1 % 2 == 1", 
              radioButtons("Mouse__E14.5_E16.5_a2col1", "Colour (Continuous data):", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Mouse__E14.5_E16.5_a2ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Mouse__E14.5_E16.5_a2lab1", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Mouse__E14.5_E16.5_a2oup1.ui"))), 
        downloadButton("Mouse__E14.5_E16.5_a2oup1.pdf", "Download PDF"), 
        downloadButton("Mouse__E14.5_E16.5_a2oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a2oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a2oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      ), # End of column (6 space) 
      column( 
        6, h4("Cell information 2"), 
        fluidRow( 
          column( 
            6, selectInput("Mouse__E14.5_E16.5_a2inp2", "Cell information:", 
                           choices = Mouse__E14.5_E16.5_conf$UI, 
                           selected = Mouse__E14.5_E16.5_def$meta2) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Cell information to colour cells by", 
                     content = c("Select cell information to colour cells", 
                                 "- Categorical covariates have a fixed colour palette", 
                                 paste0("- Continuous covariates are coloured in a ",  
                                        "Blue-Yellow-Red colour scheme, which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Mouse__E14.5_E16.5_a2tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Mouse__E14.5_E16.5_a2tog2 % 2 == 1", 
              radioButtons("Mouse__E14.5_E16.5_a2col2", "Colour (Continuous data):", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "Blue-Yellow-Red"), 
              radioButtons("Mouse__E14.5_E16.5_a2ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Original", inline = TRUE), 
              checkboxInput("Mouse__E14.5_E16.5_a2lab2", "Show cell info labels", value = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Mouse__E14.5_E16.5_a2oup2.ui"))), 
        downloadButton("Mouse__E14.5_E16.5_a2oup2.pdf", "Download PDF"), 
        downloadButton("Mouse__E14.5_E16.5_a2oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a2oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a2oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
   
  ### Tab1.a3: geneExpr vs geneExpr on dimRed 
  tabPanel( 
    HTML("GeneExpr vs GeneExpr"), 
    h4("Gene expression vs gene expression on dimension reduction"), 
    "In this tab, users can visualise two gene expressions side-by-side ", 
    "on low-dimensional representions.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, h4("Dimension Reduction"), 
        fluidRow( 
          column( 
            12, selectInput("Mouse__E14.5_E16.5_a3drX", "X-axis:", choices = Mouse__E14.5_E16.5_conf[dimred == TRUE]$UI, 
                           selected = Mouse__E14.5_E16.5_def$dimred[1]), 
            selectInput("Mouse__E14.5_E16.5_a3drY", "Y-axis:", choices = Mouse__E14.5_E16.5_conf[dimred == TRUE]$UI, 
                        selected = Mouse__E14.5_E16.5_def$dimred[2])) 
        ) 
      ), # End of column (6 space) 
      column( 
        3, actionButton("Mouse__E14.5_E16.5_a3togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_a3togL % 2 == 1", 
          selectInput("Mouse__E14.5_E16.5_a3sub1", "Cell information to subset:", 
                      choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                      selected = Mouse__E14.5_E16.5_def$grp1), 
          uiOutput("Mouse__E14.5_E16.5_a3sub1.ui"), 
          actionButton("Mouse__E14.5_E16.5_a3sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Mouse__E14.5_E16.5_a3sub1non", "Deselect all groups", class = "btn btn-primary") 
        ) 
      ), # End of column (6 space) 
      column( 
        6, actionButton("Mouse__E14.5_E16.5_a3tog0", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_a3tog0 % 2 == 1", 
          fluidRow( 
            column( 
              6, sliderInput("Mouse__E14.5_E16.5_a3siz", "Point size:", 
                             min = 0, max = 4, value = 1.25, step = 0.25), 
              radioButtons("Mouse__E14.5_E16.5_a3psz", "Plot size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE), 
              radioButtons("Mouse__E14.5_E16.5_a3fsz", "Font size:", 
                           choices = c("Small", "Medium", "Large"), 
                           selected = "Medium", inline = TRUE) 
            ), 
            column( 
              6, radioButtons("Mouse__E14.5_E16.5_a3asp", "Aspect ratio:", 
                              choices = c("Square", "Fixed", "Free"), 
                              selected = "Square", inline = TRUE), 
              checkboxInput("Mouse__E14.5_E16.5_a3txt", "Show axis text", value = FALSE) 
            ) 
          ) 
        ) 
      )  # End of column (6 space) 
    ),   # End of fluidRow (4 space) 
    fluidRow( 
      column( 
        6, style="border-right: 2px solid black", h4("Gene expression 1"), 
        fluidRow( 
          column( 
            6, selectInput("Mouse__E14.5_E16.5_a3inp1", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Mouse__E14.5_E16.5_a3tog1", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Mouse__E14.5_E16.5_a3tog1 % 2 == 1", 
              radioButtons("Mouse__E14.5_E16.5_a3col1", "Colour:", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Mouse__E14.5_E16.5_a3ord1", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Mouse__E14.5_E16.5_a3oup1.ui"))), 
        downloadButton("Mouse__E14.5_E16.5_a3oup1.pdf", "Download PDF"), 
        downloadButton("Mouse__E14.5_E16.5_a3oup1.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a3oup1.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a3oup1.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      ), # End of column (6 space) 
      column( 
        6, h4("Gene expression 2"), 
        fluidRow( 
          column( 
            6, selectInput("Mouse__E14.5_E16.5_a3inp2", "Gene name:", choices=NULL) %>%  
              helper(type = "inline", size = "m", fade = TRUE, 
                     title = "Gene expression to colour cells by", 
                     content = c("Select gene to colour cells by gene expression", 
                                 paste0("- Gene expression are coloured in a ", 
                                        "White-Red colour scheme which can be ", 
                                        "changed in the plot controls"))) 
          ), 
          column( 
            6, actionButton("Mouse__E14.5_E16.5_a3tog2", "Toggle plot controls"), 
            conditionalPanel( 
              condition = "input.Mouse__E14.5_E16.5_a3tog2 % 2 == 1", 
              radioButtons("Mouse__E14.5_E16.5_a3col2", "Colour:", 
                           choices = c("White-Red", "Blue-Yellow-Red", 
                                       "Yellow-Green-Purple"), 
                           selected = "White-Red"), 
              radioButtons("Mouse__E14.5_E16.5_a3ord2", "Plot order:", 
                           choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                           selected = "Max-1st", inline = TRUE) 
            ) 
          ) 
        ), 
        fluidRow(column(12, uiOutput("Mouse__E14.5_E16.5_a3oup2.ui"))), 
        downloadButton("Mouse__E14.5_E16.5_a3oup2.pdf", "Download PDF"), 
        downloadButton("Mouse__E14.5_E16.5_a3oup2.png", "Download PNG"), br(), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a3oup2.h", "PDF / PNG height:", width = "138px", 
                         min = 4, max = 20, value = 6, step = 0.5)), 
        div(style="display:inline-block", 
            numericInput("Mouse__E14.5_E16.5_a3oup2.w", "PDF / PNG width:", width = "138px", 
                         min = 4, max = 20, value = 8, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  ),     # End of tab (2 space) 
 
 ### Tab1.b2: Gene coexpression plot 
 tabPanel( 
   HTML("Gene coexpression"), 
   h4("Coexpression of two genes on reduced dimensions"), 
   "In this tab, users can visualise the coexpression of two genes ", 
   "on low-dimensional representions.", 
   br(),br(), 
   fluidRow( 
     column( 
       3, h4("Dimension Reduction"), 
       fluidRow( 
         column( 
           12, selectInput("Mouse__E14.5_E16.5_b2drX", "X-axis:", choices = Mouse__E14.5_E16.5_conf[dimred == TRUE]$UI, 
                           selected = Mouse__E14.5_E16.5_def$dimred[1]), 
           selectInput("Mouse__E14.5_E16.5_b2drY", "Y-axis:", choices = Mouse__E14.5_E16.5_conf[dimred == TRUE]$UI, 
                       selected = Mouse__E14.5_E16.5_def$dimred[2])) 
       ) 
     ), # End of column (6 space) 
     column( 
       3, actionButton("Mouse__E14.5_E16.5_b2togL", "Toggle to subset cells"), 
       conditionalPanel( 
         condition = "input.Mouse__E14.5_E16.5_b2togL % 2 == 1", 
         selectInput("Mouse__E14.5_E16.5_b2sub1", "Cell information to subset:", 
                     choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                    selected = Mouse__E14.5_E16.5_def$grp1), 
         uiOutput("Mouse__E14.5_E16.5_b2sub1.ui"), 
         actionButton("Mouse__E14.5_E16.5_b2sub1all", "Select all groups", class = "btn btn-primary"), 
         actionButton("Mouse__E14.5_E16.5_b2sub1non", "Deselect all groups", class = "btn btn-primary") 
       ) 
     ), # End of column (6 space) 
     column( 
       6, actionButton("Mouse__E14.5_E16.5_b2tog0", "Toggle graphics controls"), 
       conditionalPanel( 
         condition = "input.Mouse__E14.5_E16.5_b2tog0 % 2 == 1", 
         fluidRow( 
           column( 
             6, sliderInput("Mouse__E14.5_E16.5_b2siz", "Point size:", 
                            min = 0, max = 4, value = 1.25, step = 0.25), 
             radioButtons("Mouse__E14.5_E16.5_b2psz", "Plot size:", 
                          choices = c("Small", "Medium", "Large"), 
                          selected = "Medium", inline = TRUE), 
             radioButtons("Mouse__E14.5_E16.5_b2fsz", "Font size:", 
                          choices = c("Small", "Medium", "Large"), 
                          selected = "Medium", inline = TRUE) 
           ), 
           column( 
             6, radioButtons("Mouse__E14.5_E16.5_b2asp", "Aspect ratio:", 
                             choices = c("Square", "Fixed", "Free"), 
                             selected = "Square", inline = TRUE), 
             checkboxInput("Mouse__E14.5_E16.5_b2txt", "Show axis text", value = FALSE) 
           ) 
         ) 
       ) 
     )  # End of column (6 space) 
   ),   # End of fluidRow (4 space) 
   fluidRow( 
     column( 
       3, style="border-right: 2px solid black", h4("Gene Expression"), 
       selectInput("Mouse__E14.5_E16.5_b2inp1", "Gene 1:", choices=NULL) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
               title = "Gene expression to colour cells by", 
               content = c("Select gene to colour cells by gene expression", 
                          paste0("- Gene expression are coloured in a ", 
                                 "White-Red colour scheme which can be ", 
                                 "changed in the plot controls"))), 
       selectInput("Mouse__E14.5_E16.5_b2inp2", "Gene 2:", choices=NULL) %>% 
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Gene expression to colour cells by", 
                content = c("Select gene to colour cells by gene expression", 
                            paste0("- Gene expression are coloured in a ", 
                                   "White-Blue colour scheme which can be ", 
                                   "changed in the plot controls"))), 
       actionButton("Mouse__E14.5_E16.5_b2tog1", "Toggle plot controls"), 
       conditionalPanel( 
         condition = "input.Mouse__E14.5_E16.5_b2tog1 % 2 == 1", 
         radioButtons("Mouse__E14.5_E16.5_b2col1", "Colour:", 
                      choices = c("Red (Gene1); Blue (Gene2)", 
                                  "Orange (Gene1); Blue (Gene2)", 
                                  "Red (Gene1); Green (Gene2)", 
                                  "Green (Gene1); Blue (Gene2)"), 
                      selected = "Red (Gene1); Blue (Gene2)"), 
         radioButtons("Mouse__E14.5_E16.5_b2ord1", "Plot order:", 
                      choices = c("Max-1st", "Min-1st", "Original", "Random"), 
                      selected = "Max-1st", inline = TRUE) 
       ) 
     ), # End of column (6 space) 
     column( 
       6, style="border-right: 2px solid black", 
       uiOutput("Mouse__E14.5_E16.5_b2oup1.ui"), 
       downloadButton("Mouse__E14.5_E16.5_b2oup1.pdf", "Download PDF"), 
       downloadButton("Mouse__E14.5_E16.5_b2oup1.png", "Download PNG"), br(), 
       div(style="display:inline-block", 
           numericInput("Mouse__E14.5_E16.5_b2oup1.h", "PDF / PNG height:", width = "138px", 
                        min = 4, max = 20, value = 8, step = 0.5)), 
       div(style="display:inline-block", 
           numericInput("Mouse__E14.5_E16.5_b2oup1.w", "PDF / PNG width:", width = "138px", 
                        min = 4, max = 20, value = 10, step = 0.5)) 
     ), # End of column (6 space) 
     column( 
       3, uiOutput("Mouse__E14.5_E16.5_b2oup2.ui"), 
       downloadButton("Mouse__E14.5_E16.5_b2oup2.pdf", "Download PDF"), 
       downloadButton("Mouse__E14.5_E16.5_b2oup2.png", "Download PNG"), 
       br(), h4("Cell numbers"), 
       dataTableOutput("Mouse__E14.5_E16.5_b2.dt") 
     )  # End of column (6 space) 
   )    # End of fluidRow (4 space) 
 ),     # End of tab (2 space) 
 
 ### Tab1.c1: violinplot / boxplot 
 tabPanel( 
    HTML("Violinplot / Boxplot"),  
   h4("Cell information / gene expression violin plot / box plot"), 
   "In this tab, users can visualise the gene expression or continuous cell information ",  
   "(e.g. Number of UMIs / module score) across groups of cells (e.g. libary / clusters).", 
   br(),br(), 
   fluidRow( 
     column( 
       3, style="border-right: 2px solid black", 
       selectInput("Mouse__E14.5_E16.5_c1inp1", "Cell information (X-axis):", 
                   choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                   selected = Mouse__E14.5_E16.5_def$grp1) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Cell information to group cells by",  
                content = c("Select categorical cell information to group cells by",  
                            "- Single cells are grouped by this categorical covariate",  
                            "- Plotted as the X-axis of the violin plot / box plot")),  
       selectInput("Mouse__E14.5_E16.5_c1inp2", "Cell Info / Gene name (Y-axis):", choices=NULL) %>%  
         helper(type = "inline", size = "m", fade = TRUE, 
                title = "Cell Info / Gene to plot", 
                content = c("Select cell info / gene to plot on Y-axis", 
                            "- Can be continuous cell information (e.g. nUMIs / scores)", 
                            "- Can also be gene expression")), 
       radioButtons("Mouse__E14.5_E16.5_c1typ", "Plot type:", 
                    choices = c("violin", "boxplot"), 
                    selected = "violin", inline = TRUE), 
       checkboxInput("Mouse__E14.5_E16.5_c1pts", "Show data points", value = FALSE), 
       actionButton("Mouse__E14.5_E16.5_c1togL", "Toggle to subset cells"), 
       conditionalPanel( 
         condition = "input.Mouse__E14.5_E16.5_c1togL % 2 == 1", 
         selectInput("Mouse__E14.5_E16.5_c1sub1", "Cell information to subset:", 
                     choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                     selected = Mouse__E14.5_E16.5_def$grp1), 
         uiOutput("Mouse__E14.5_E16.5_c1sub1.ui"), 
         actionButton("Mouse__E14.5_E16.5_c1sub1all", "Select all groups", class = "btn btn-primary"), 
         actionButton("Mouse__E14.5_E16.5_c1sub1non", "Deselect all groups", class = "btn btn-primary") 
       ), br(), br(), 
       actionButton("Mouse__E14.5_E16.5_c1tog", "Toggle graphics controls"), 
       conditionalPanel( 
         condition = "input.Mouse__E14.5_E16.5_c1tog % 2 == 1", 
         sliderInput("Mouse__E14.5_E16.5_c1siz", "Data point size:",  
                     min = 0, max = 4, value = 1.25, step = 0.25),  
         radioButtons("Mouse__E14.5_E16.5_c1psz", "Plot size:", 
                      choices = c("Small", "Medium", "Large"), 
                      selected = "Medium", inline = TRUE), 
         radioButtons("Mouse__E14.5_E16.5_c1fsz", "Font size:", 
                      choices = c("Small", "Medium", "Large"), 
                      selected = "Medium", inline = TRUE)) 
     ), # End of column (6 space) 
     column(9, uiOutput("Mouse__E14.5_E16.5_c1oup.ui"),  
            downloadButton("Mouse__E14.5_E16.5_c1oup.pdf", "Download PDF"),  
            downloadButton("Mouse__E14.5_E16.5_c1oup.png", "Download PNG"), br(), 
            div(style="display:inline-block", 
                numericInput("Mouse__E14.5_E16.5_c1oup.h", "PDF / PNG height:", width = "138px", 
                             min = 4, max = 20, value = 8, step = 0.5)), 
            div(style="display:inline-block", 
                numericInput("Mouse__E14.5_E16.5_c1oup.w", "PDF / PNG width:", width = "138px", 
                             min = 4, max = 20, value = 10, step = 0.5)) 
     )  # End of column (6 space) 
   )    # End of fluidRow (4 space) 
 ),     # End of tab (2 space) 
 
### Tab1.c2: Proportion plot 
tabPanel( 
  HTML("Proportion plot"), 
  h4("Proportion / cell numbers across different cell information"), 
  "In this tab, users can visualise the composition of single cells based on one discrete ", 
  "cell information across another discrete cell information. ",  
  "Usage examples include the library or cellcycle composition across clusters.", 
  br(),br(), 
  fluidRow( 
    column( 
      3, style="border-right: 2px solid black", 
      selectInput("Mouse__E14.5_E16.5_c2inp1", "Cell information to plot (X-axis):", 
                  choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                  selected = Mouse__E14.5_E16.5_def$grp2) %>%  
        helper(type = "inline", size = "m", fade = TRUE, 
               title = "Cell information to plot cells by",  
               content = c("Select categorical cell information to plot cells by", 
                           "- Plotted as the X-axis of the proportion plot")), 
      selectInput("Mouse__E14.5_E16.5_c2inp2", "Cell information to group / colour by:", 
                  choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                  selected = Mouse__E14.5_E16.5_def$grp1) %>%  
        helper(type = "inline", size = "m", fade = TRUE, 
               title = "Cell information to group / colour cells by", 
               content = c("Select categorical cell information to group / colour cells by", 
                           "- Proportion / cell numbers are shown in different colours")), 
      radioButtons("Mouse__E14.5_E16.5_c2typ", "Plot value:", 
                   choices = c("Proportion", "CellNumbers"), 
                   selected = "Proportion", inline = TRUE), 
      checkboxInput("Mouse__E14.5_E16.5_c2flp", "Flip X/Y", value = FALSE), 
      actionButton("Mouse__E14.5_E16.5_c2togL", "Toggle to subset cells"), 
      conditionalPanel( 
        condition = "input.Mouse__E14.5_E16.5_c2togL % 2 == 1", 
        selectInput("Mouse__E14.5_E16.5_c2sub1", "Cell information to subset:", 
                    choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                    selected = Mouse__E14.5_E16.5_def$grp1), 
        uiOutput("Mouse__E14.5_E16.5_c2sub1.ui"), 
        actionButton("Mouse__E14.5_E16.5_c2sub1all", "Select all groups", class = "btn btn-primary"), 
        actionButton("Mouse__E14.5_E16.5_c2sub1non", "Deselect all groups", class = "btn btn-primary") 
      ), br(), br(), 
      actionButton("Mouse__E14.5_E16.5_c2tog", "Toggle graphics controls"), 
      conditionalPanel( 
        condition = "input.Mouse__E14.5_E16.5_c2tog % 2 == 1", 
        radioButtons("Mouse__E14.5_E16.5_c2psz", "Plot size:", 
                     choices = c("Small", "Medium", "Large"), 
                     selected = "Medium", inline = TRUE), 
        radioButtons("Mouse__E14.5_E16.5_c2fsz", "Font size:", 
                     choices = c("Small", "Medium", "Large"), 
                     selected = "Medium", inline = TRUE)) 
    ), # End of column (6 space) 
    column(9, uiOutput("Mouse__E14.5_E16.5_c2oup.ui"),  
           downloadButton("Mouse__E14.5_E16.5_c2oup.pdf", "Download PDF"),  
           downloadButton("Mouse__E14.5_E16.5_c2oup.png", "Download PNG"), br(), 
           div(style="display:inline-block", 
               numericInput("Mouse__E14.5_E16.5_c2oup.h", "PDF / PNG height:", width = "138px", 
                            min = 4, max = 20, value = 8, step = 0.5)), 
           div(style="display:inline-block", 
               numericInput("Mouse__E14.5_E16.5_c2oup.w", "PDF / PNG width:", width = "138px", 
                            min = 4, max = 20, value = 10, step = 0.5)) 
    )  # End of column (6 space) 
  )    # End of fluidRow (4 space) 
),     # End of tab (2 space) 
 
  ### Tab1.d1: Multiple gene expr 
  tabPanel( 
    HTML("Bubbleplot / Heatmap"), 
    h4("Gene expression bubbleplot / heatmap"), 
    "In this tab, users can visualise the gene expression patterns of ", 
    "multiple genes grouped by categorical cell information (e.g. library / cluster).", br(), 
    "The normalised expression are averaged, log-transformed and then plotted.", 
    br(),br(), 
    fluidRow( 
      column( 
        3, style="border-right: 2px solid black", 
        textAreaInput("Mouse__E14.5_E16.5_d1inp", HTML("List of gene names <br /> 
                                          (Max 50 genes, separated <br /> 
                                           by , or ; or newline):"), 
                      height = "200px", 
                      value = paste0(Mouse__E14.5_E16.5_def$genes, collapse = ", ")) %>% 
          helper(type = "inline", size = "m", fade = TRUE, 
                 title = "List of genes to plot on bubbleplot / heatmap", 
                 content = c("Input genes to plot", 
                             "- Maximum 50 genes (due to ploting space limitations)", 
                             "- Genes should be separated by comma, semicolon or newline")), 
        selectInput("Mouse__E14.5_E16.5_d1grp", "Group by:", 
                    choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                    selected = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI[1]) %>% 
          helper(type = "inline", size = "m", fade = TRUE, 
                 title = "Cell information to group cells by", 
                 content = c("Select categorical cell information to group cells by", 
                             "- Single cells are grouped by this categorical covariate", 
                             "- Plotted as the X-axis of the bubbleplot / heatmap")), 
        radioButtons("Mouse__E14.5_E16.5_d1plt", "Plot type:", 
                     choices = c("Bubbleplot", "Heatmap"), 
                     selected = "Bubbleplot", inline = TRUE), 
        checkboxInput("Mouse__E14.5_E16.5_d1scl", "Scale gene expression", value = TRUE), 
        checkboxInput("Mouse__E14.5_E16.5_d1row", "Cluster rows (genes)", value = TRUE), 
        checkboxInput("Mouse__E14.5_E16.5_d1col", "Cluster columns (samples)", value = FALSE), 
        br(), 
        actionButton("Mouse__E14.5_E16.5_d1togL", "Toggle to subset cells"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_d1togL % 2 == 1", 
          selectInput("Mouse__E14.5_E16.5_d1sub1", "Cell information to subset:", 
                      choices = Mouse__E14.5_E16.5_conf[grp == TRUE]$UI, 
                      selected = Mouse__E14.5_E16.5_def$grp1), 
          uiOutput("Mouse__E14.5_E16.5_d1sub1.ui"), 
          actionButton("Mouse__E14.5_E16.5_d1sub1all", "Select all groups", class = "btn btn-primary"), 
          actionButton("Mouse__E14.5_E16.5_d1sub1non", "Deselect all groups", class = "btn btn-primary") 
        ), br(), br(), 
        actionButton("Mouse__E14.5_E16.5_d1tog", "Toggle graphics controls"), 
        conditionalPanel( 
          condition = "input.Mouse__E14.5_E16.5_d1tog % 2 == 1", 
          radioButtons("Mouse__E14.5_E16.5_d1cols", "Colour scheme:", 
                       choices = c("White-Red", "Blue-Yellow-Red", 
                                   "Yellow-Green-Purple"), 
                       selected = "Blue-Yellow-Red"), 
          radioButtons("Mouse__E14.5_E16.5_d1psz", "Plot size:", 
                       choices = c("Small", "Medium", "Large"), 
                       selected = "Medium", inline = TRUE), 
          radioButtons("Mouse__E14.5_E16.5_d1fsz", "Font size:", 
                       choices = c("Small", "Medium", "Large"), 
                       selected = "Medium", inline = TRUE)) 
      ), # End of column (6 space) 
      column(9, h4(htmlOutput("Mouse__E14.5_E16.5_d1oupTxt")), 
             uiOutput("Mouse__E14.5_E16.5_d1oup.ui"), 
             downloadButton("Mouse__E14.5_E16.5_d1oup.pdf", "Download PDF"), 
             downloadButton("Mouse__E14.5_E16.5_d1oup.png", "Download PNG"), br(), 
             div(style="display:inline-block", 
                 numericInput("Mouse__E14.5_E16.5_d1oup.h", "PDF / PNG height:", width = "138px", 
                              min = 4, max = 20, value = 10, step = 0.5)), 
             div(style="display:inline-block", 
                 numericInput("Mouse__E14.5_E16.5_d1oup.w", "PDF / PNG width:", width = "138px", 
                              min = 4, max = 20, value = 10, step = 0.5)) 
      )  # End of column (6 space) 
    )    # End of fluidRow (4 space) 
  )      # End of tab (2 space) 
   ), 

   
br(), 
p(strong("Reference: "),"Qian Xin, Zongcheng Li, Siyuan Hou et al. ","Decoding endothelial heterogeneity and evolution in human, macaque and mouse organ primordia at single-cell resolution ",em("Nature Cardiovascular Research "),strong("xxx, "),"xxx-xxx ","(2026) ","doi: 10.1038/sxxxxxxxxxxxxx ",a("[Link]", href = "https://www.nature.com/articles/sxxxxxxxxxxxxx", target="_blank"),style = "font-size: 125%;"), 
p(em("This webpage was made using "), a("ShinyCell", 
  href = "https://github.com/SGDDNB/ShinyCell",target="_blank")), 
br(),br(),br(),br(),br() 
))) 
 
 
 
 