shinyServer(function(session, input, output) {
  options(shiny.maxRequestSize = 30 * 1024^2)
  
  # Global variables
  rv <- reactiveValues(data = list(), sequence = list(), activeFile = NULL, results = list(),
                       tmpData = NULL, tmpSequence = NULL, choices = NULL, drift_plot_select = 1, info = vector("character"))
  
  userConfirmation <- reactiveVal(FALSE)
  disable("upload")
  
  rankings_merge <- data.frame(
    name = c("high", "medium", "low"),
    priority = c(1, 2, 3)
  )
  
  massCorrection <- read.csv("./csvfiles/adducts.csv")
  
  # Window/panel selection
  observeEvent(list(c(input$sequence, input$example, input$upload)), {
    windowselect("sequence")
  }, ignoreInit = T
  )
  observeEvent(input$explore, {
    windowselect("datatable")
  })
  observeEvent(input$export, {
    windowselect("export")
  })
  observeEvent(input$statistics_button, {
    windowselect("statistics")
  })
  
  
  ### Functions ###
  
  initializeVariables <- function() {
    rv$results[[length(rv$results) + 1]] <- list()
  }
  
  createDownloadHandler <- function(type, fileExtension, dataFunc) {
    function(x) {
      output[[paste0("dwn_", type, x)]] <- downloadHandler(
        filename = function() {
          paste0(names(rv$data[x]), "_", type, fileExtension)
        },
        content = function(file) {
          dataToWrite <- dataFunc(rv, x)  # Pass rv and x to the data function
          if(fileExtension == ".csv") {
            write.csv(dataToWrite, file, row.names = FALSE)
          } else if(fileExtension == ".xlsx") {
            write_xlsx(dataToWrite, file)
          } else if(fileExtension == ".txt") {
            writeLines(dataToWrite, file)
          }
        }
      )
    }
  }
  
  renderDownloadUI <- function(idPrefix, labelSuffix) {
    renderUI({
      lapply(seq_len(length(rv$choices)), function(x) {
        fluidRow(column(12, downloadLink(paste0(idPrefix, x), paste0(rv$choices[x], labelSuffix))))
      })
    })
  }
  
  updateDataAndSequence <- function(notificationMessage, newFileInput, suffix, additionalInfo = NULL) {
    if (is.null(rv$tmpData)) {
      showNotification(notificationMessage, type = "error")
    } else {
      if (newFileInput) {
        newIndex <- length(rv$data) + 1
        rv$data[[newIndex]] <- rv$tmpData
        rv$sequence[[newIndex]] <- rv$tmpSequence
        newName <- paste0(names(rv$data)[rv$activeFile], suffix)
        names(rv$data)[newIndex] <- newName
        if (!is.null(additionalInfo)) {
          rv$info[newIndex] <- paste(ifelse(is.na(rv$info[rv$activeFile]), "", rv$info[rv$activeFile]), additionalInfo, "\n")
        }
        initializeVariables()
        rv$activeFile <- newIndex
      } else {
        rv$data[[rv$activeFile]] <- rv$tmpData
        rv$sequence[[rv$activeFile]] <- rv$tmpSequence
        names(rv$data)[rv$activeFile] <- paste0(names(rv$data)[rv$activeFile], suffix)
        if (!is.null(additionalInfo)) {
          rv$info[rv$activeFile] <- paste(ifelse(is.na(rv$info[rv$activeFile]), "", rv$info[rv$activeFile]), additionalInfo, "\n")
        }
      }
      rv$choices <- paste(seq_along(rv$data), ": ", names(rv$data))
      rv$tmpData <- NULL
      rv$tmpSequence <- NULL
    }
  }
  
  
  observeEvent(input$inputFile, { # Ensure file is uploaded before pressing Upload button
    inputFile <<- read.csv(input$inputFile$datapath, header = 1, stringsAsFactors = F, check.names = FALSE)
    enable("upload")
  })
  
  observeEvent(input$upload, {
    shinyCatch({
      #inputFile <- read.csv(input$inputFile$datapath, header = 1, stringsAsFactors = F, check.names = FALSE)
      if(input$fileType == "Samples in rows") {
        inputFile <- t(inputFile)
      }
    },
    blocking_level = 'message'
    )
    if(any(duplicated(names(inputFile)))) {
      sendSweetAlert(session, title = "Error", text = paste("Duplicate columns found."), type = "error")
    } else {
      labels <- identifyLabels(inputFile)
      initializeVariables()
      rv$sequence[[length(rv$sequence) + 1]] <- data.frame(labels, batch = NA,
                                                           order = NA, group = NA,
                                                           time = NA, paired = NA,
                                                           amount = NA)
      rv$data[[length(rv$data) + 1]] <- inputFile
      names(rv$data)[length(rv$data)] <- substr(input$inputFile$name, 1, nchar(input$inputFile$name) - 4)
      rv$choices <- paste(seq_along(rv$data), ": ", names(rv$data))
      rv$activeFile <- length(rv$data)
      updateTabItems(session, "tabs", selected = "Datainput")
      show("buttons")
    }
  })
  
  observeEvent(input$inputSequence, {
    shinyCatch({
      inputSequence <- read.csv(input$inputSequence$datapath, header = 1, stringsAsFactors = FALSE)
      colnames(inputSequence) <- tolower(colnames(inputSequence))
      inputSequence <- checkSequence(inputSequence)
    },
    blocking_level = 'message'
    )
    sequence <- rv$sequence[[rv$activeFile]]
    labeledSequence <- data.frame("sample" = row.names(sequence), sequence)
    inputSequence["sample"] <- lapply(inputSequence["sample"], as.character)
    sequence <- left_join(labeledSequence[, 1:2], inputSequence, by = "sample")
    row.names(sequence) <- sequence[, 1]
    sequence <- sequence[, -1]
    rv$sequence[[rv$activeFile]] <- sequence
    
    if(any(grepl("[^[:alnum:]]", sequence$group))) {
      showModal(
        modalDialog(
          title = "Invalid group names", size = "m", easyClose = TRUE,
          footer = list(actionButton("group_name_format", "Format names"), modalButton("Dismiss")),
          fluidRow(
            column(12, p("Invalid group names found. Group names must be alphanumeric and not include spaces."))
          )
        )
      )
    }
  })
  
  observeEvent(input$group_name_format, {
    sequence <- rv$sequence[[rv$activeFile]]
    sequence$group <- gsub("[^[:alnum:]]", "", sequence$group)
    rv$sequence[[rv$activeFile]] <- sequence
    removeModal()
  })
  
  observeEvent(input$reuseSequence, {
    inputSequence <- read.csv(input$inputSequence$datapath, header = 1, stringsAsFactors = FALSE)
    colnames(inputSequence) <- tolower(colnames(inputSequence))
    inputSequence <- checkSequence(inputSequence)
    sequence <- rv$sequence[[rv$activeFile]]
    labeledSequence <- data.frame("sample" = row.names(sequence), sequence)
    inputSequence["sample"] <- lapply(inputSequence["sample"], as.character)
    sequence <- left_join(labeledSequence[, 1:2], inputSequence, by = "sample")
    row.names(sequence) <- sequence[, 1]
    sequence <- sequence[, -1]
    rv$sequence[[rv$activeFile]] <- sequence
  })
  
  observeEvent(input$editColumns, {
    showModal(
      modalDialog(
        title = "Edit columns", size = "s", easyClose = TRUE,
        footer = list(actionButton("edit_cols_confirm", "Confirm"), modalButton("Dismiss")),
        fluidRow(
          column(width = 9, h4("Column name")),
          column(width = 3, style = "text-align: left;", h4("Keep"))
        ),
        lapply(seq(ncol(rv$data[[rv$activeFile]])), function(x) {
          fluidRow(
            column(
              width = 9,
              textInput(paste0("column_edit_name", x), NULL, value = colnames(rv$data[[rv$activeFile]])[x])
            ),
            column(
              width = 3, style = "text-align: center;",
              prettyCheckbox(paste0("columns_to_keep", x), NULL, status = "info", value = T)
            ),
          )
        })
      )
    )
  })
  
  observeEvent(input$edit_cols_confirm, {
    ncol <- ncol(rv$data[[rv$activeFile]])
    column_names <- character()
    column_names <- sapply(seq(ncol), function(x) {
      input[[paste0("column_edit_name", x)]]
    })
    if(!checkDuplicates(column_names)) {
      isolate(colnames(rv$data[[rv$activeFile]]) <- column_names)
      isolate(row.names(rv$sequence[[rv$activeFile]]) <- column_names)
      keep <- sapply(seq(ncol), function(x) input[[paste0("columns_to_keep", x)]])
      rv$data[[rv$activeFile]] <- rv$data[[rv$activeFile]][, keep]
      rv$sequence[[rv$activeFile]] <- rv$sequence[[rv$activeFile]][keep, ]
    }
    removeModal()
  })
  
  observeEvent(input$editGroups, {
    sequence <- rv$sequence[[rv$activeFile]]
    unique_groups <- unique(na.omit(sequence[, 4]))
    # Generate UI elements for each group
    group_ui_elements <- lapply(seq(unique_groups), function(x) {
      group <- unique_groups[x]
      fluidRow(
        column(3, h5(group)),
        column(9,
               textInput(paste0("edit_nickname", group), NULL, value = NULL)
        ),
      )
    })
    showModal(
      modalDialog(
        title = "Edit Group Nicknames", size = "s", easyClose = TRUE,
        footer = list(actionButton("group_edit_confirm", "Confirm"), modalButton("Dismiss")),
        fluidRow(
          column(3, h4("Group")),
          column(9, h4("Nickname"))
        ), 
        do.call(tagList, group_ui_elements)
      )
    )
  })
  
  observeEvent(input$group_edit_confirm, {
    sequence <- rv$sequence[[rv$activeFile]]
    groups <- sequence[, 4]
    for (x in seq_along(groups)) {
      if (!is.na(groups[x])) {
        input_x <- input[[paste0("edit_nickname", groups[x])]]
        if (nchar(input_x) != 0 & isValidName(input_x)) {
          sequence[x, 4] <- input_x
        }
      }
    }
    rv$sequence[[rv$activeFile]] <- sequence
    removeModal()
  })
  
  observeEvent(input$example, {
    # Load example files
    # Negative ion mode
    data <- read.csv("data_test.csv", stringsAsFactors = FALSE)
    sequence <- read.csv("seq_test.csv", stringsAsFactors = FALSE)
    row.names(sequence) <- sequence[, 1]
    sequence <- sequence[, -1]
    rv$sequence[[length(rv$sequence) + 1]] <- sequence
    rv$data[[length(rv$data) + 1]] <- data
    names(rv$data)[length(rv$data)] <- "Liverfetus_negative"
    initializeVariables()
    
    # Positive ion mode
    data <- read.csv("./example_files/Liverfetus_lipid_pos1.csv", stringsAsFactors = FALSE)
    sequence <- read.csv("./example_files/fetus seq pos.csv", stringsAsFactors = FALSE)
    row.names(sequence) <- sequence[, 1]
    sequence <- sequence[, -1]
    rv$sequence[[length(rv$sequence) + 1]] <- sequence
    rv$data[[length(rv$data) + 1]] <- data
    names(rv$data)[length(rv$data)] <- "Liverfetus_positive"
    initializeVariables()
    rv$choices <- paste(seq_along(rv$data), ": ", names(rv$data))
    
    updateTabItems(session, "tabs", selected = "Datainput")
    show("buttons")
    updateCollapse(session, "menu", close = "Data input")
    disable("example")
  })
  
  # Update selected data
  observeEvent(input$selectDataset, ignoreInit = TRUE, {
    rv$activeFile <- which(rv$choices %in% input$selectDataset)
    
    output$seq_table <- renderDT(rv$sequence[[rv$activeFile]], extensions = 'Responsive', server = F, 
                                 editable = T, selection = 'none', options = list(pageLength = nrow(rv$sequence[[rv$activeFile]]), 
                                                                                  scrollX = TRUE))
    
    output$diboxtitle <- renderText(names(rv$data[rv$activeFile]))
    
    output$dttable <- renderDT(rv$data[[rv$activeFile]], rownames = FALSE, options = list(scrollX = TRUE, scrollY = "700px"))
    
    output$dt_drift_panel <- renderDT(rv$data[[rv$activeFile]][rv$sequence[[rv$activeFile]][, 1] %in% "Name"], rownames = FALSE, 
                                      options = list(autoWidth = TRUE, scrollY = "700px", pageLength = 20))
    
    output$dt_boxplot_panel <- renderDT(rv$data[[rv$activeFile]][rv$sequence[[rv$activeFile]][, 1] %in% "Name"], rownames = FALSE, 
                                        options = list(autoWidth = TRUE, scrollY = "700px", pageLength = 20))
    
    data <- rv$data[[rv$activeFile]]
    sequence <- rv$sequence[[rv$activeFile]]
    output$histogram <- renderPlotly({
      samples <- data[, sequence[ , 'labels'] %in% "Sample"]
      medians <- apply(samples, 2, median, na.rm = TRUE)
      median_data <- data.frame(
        Sample = names(medians),
        Median = medians
      )
      ggplot(median_data, aes(x = Sample, y = Median)) +
        geom_col(fill = "skyblue", color = "black", width = 0.7) +
        labs(x = "Samples", y = "Median") +
        theme_minimal() +
        theme(axis.text.x = element_blank())
    })
    
    output$histogram_qc <- renderUI({
      QCs <- data[, sequence[ , 'labels'] %in% "QC"]
      if(ncol(QCs) > 0) {
        medians <- apply(QCs, 2, median, na.rm = TRUE)
        median_QC <- data.frame(
          QC = names(medians),
          Median = medians
        )
        plotlyOutput("qc_distribution")
        output$qc_distribution <- renderPlotly({
          ggplot(median_QC, aes(x = QC, y = Median)) +
            geom_col(fill = "skyblue", color = "black") +
            labs(x = "Sample", y = "Median") +
            theme_minimal()
        })
      }
      else {
        textOutput("No columns labeled QC.")
      } 
    })
    
    if (sum(rv$sequence[[rv$activeFile]][, 1] %in% "Name") == 1) { #TODO check if this check is needed
      internalStandards <- findInternalStandards(rv$data[[rv$activeFile]][rv$sequence[[rv$activeFile]][, 1] %in% "Name"])
      updateCheckboxGroupInput(session, "isChoose", choices = internalStandards, selected = internalStandards)
      enable("normalizeIS"); enable("removeIS"); enable("saveIS")
      if(length(internalStandards) == 0) {
        disable("normalizeIS"); disable("removeIS"); disable("saveIS")
      } 
    }
  })
  
  # Observer for list of all the datasets 
  observeEvent(rv$choices, {
    choices <- rv$choices
    num_datasets <- length(choices)
    
    output$downloadSequence <- downloadHandler(
      filename <- function() {
        paste0(names(rv$data[rv$activeFile]), "_seq.csv")
      },
      content = function(file) {
        write.csv(cbind("sample" = rownames(rv$sequence[[rv$activeFile]]), rv$sequence[[rv$activeFile]]), file, row.names = FALSE) # TODO
      }
    )
    
    # Export panel
    output$export_ui <- renderDownloadUI("dwn_general", ".csv")
    output$export_metabo <- renderDownloadUI("dwn_metabo", "_metabo.csv")
    output$export_stats <- renderDownloadUI("dwn_stats", "_results.xlsx")
    output$export_settings <- renderDownloadUI("dwn_settings", ".txt")
    
    #    lapply(seq_len(num_datasets), createDownloadHandler("general", ".csv", rv$data[[rv$activeFile]]))
    #    lapply(seq_len(num_datasets), createDownloadHandler("stats", ".xlsx", rv$results[[rv$activeFile]]))
    #    lapply(seq_len(num_datasets), createDownloadHandler("settings", ".txt", rv$info[[rv$activeFile]]))
    #    lapply(seq_len(num_datasets), createDownloadHandler("metabo", ".csv", getMetaboData))
    
    lapply(1:length(rv$choices), function(x) {
      output[[paste0("dwn_stats", x)]] <- downloadHandler(
        filename = function() {
          paste0(names(rv$data[x]), "_results.xlsx")
        },
        content = function(file) {
          write_xlsx(rv$results[[x]], file)
        }
      )
    })
    lapply(1:length(rv$choices), function(x) {
      output[[paste0("dwn_general", x)]] <- downloadHandler(
        filename = function() {
          paste0(names(rv$data[x]), ".csv")
        },
        content = function(file) {
          write.csv(rv$data[[x]], file, row.names = FALSE)
        }
      )
    })
    lapply(1:length(rv$choices), function(x) {
      output[[paste0("dwn_settings", x)]] <- downloadHandler(
        filename = function() {
          paste0(names(rv$data[x]), ".txt")
        },
        content = function(file) {
          write.csv(rv$info[x], file, row.names = FALSE)
        }
      )
    })
    lapply(1:length(rv$choices), function(x) {
      dat <- rv$data[[x]]
      seq <- rv$sequence[[x]]
      seq[seq[, 1] %in% "QC", 4] <- "QC"
      group <- c("", seq[seq[, 1] %in% c("Sample", "QC"), 4])
      outdat <- data.frame(dat[seq[, 1] %in% "Name"], dat[seq[, 1] %in% c("Sample", "QC")])
      outdat <- rbind(group, outdat)
      output[[paste0("dwn_metabo", x)]] <- downloadHandler(
        filename = function() {
          paste0(names(rv$data[x]), "_metabo.csv")
        },
        content = function(file) {
          write.csv(outdat, file, row.names = FALSE)
        }
      )
    })
    
    updateCheckboxGroupInput(session, "export_xml_list", choices = choices, selected = NULL)
    updateCheckboxGroupInput(session, "filesToRemove", choices = names(rv$data), selected = NULL)
    updateSelectInput(session, "drift_select", choices = c("None", choices))
    
    inputs <- c("selectDataset", "mergeFile", "selectpca1", "selectpca2")
    selected <- ifelse(is.null(rv$activeFile), length(choices), rv$activeFile)
    for(input in inputs) {
      updateSelectInput(session, input, choices = choices, selected = choices[selected])
    }
  })
  
  observeEvent(input$removeFiles, {
    if (is.null(input$filesToRemove)) {
      showNotification("No files selected.", type = "error")
    } else if(length(input$filesToRemove) == length(rv$choices)) {
      showNotification("At least one file must be kept.", type = "error")
    } else {
      keep <- !names(rv$data) %in% input$filesToRemove      
      rv$data <- rv$data[keep]
      rv$sequence <- rv$sequence[keep]
      rv$info <- rv$info[keep]
      rv$results <- rv$results[keep]
      rv$activeFile <- length(rv$data)
      rv$choices <- paste(seq_along(rv$data), ": ", names(rv$data))
      showNotification("Files removed.", type = "message")
    }
  })
  
  observeEvent(input$export_xml_list, {
    output$export_xml <- downloadHandler(
      filename = function() {
        paste0(names(rv$data[rv$choices %in% input$export_xml_list])[1], ".xlsx")
      },
      content = function(file) {
        write_xlsx(rv$data[rv$choices %in% input$export_xml_list], file)
      }
    )
  })
  
  observeEvent(input$seq_table_cell_edit, {
    sequence <- rv$sequence[[rv$activeFile]]
    info <- input$seq_table_cell_edit
    str(info)
    i <- info$row
    j <- info$col
    v <- info$value
    if(j == 1) {
      sendSweetAlert(session, title = "Warning", text = "Column 'labels' cannot be edited", type = "warning")
    } else {
      sequence[i, j] <- v
      rv$sequence[[rv$activeFile]] <- sequence
    }
  })
  
  observeEvent(input$updateSequence, {
    if (!is.null(rv$activeFile) && !is.null(rv$tmpSequence)) {
      rv$sequence[[rv$activeFile]] <- rv$tmpSequence
      rv$tmpSequence <- NULL
    } else {
      showNotification("No changes to update", type = "message")
    }
  })
  
  
  ## Blank filtration ##
  
  observeEvent(input$blankFiltrate, {
    if(is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else if (!"QC" %in% rv$sequence[[rv$activeFile]][, 1]) {
      showNotification("Data must have at least 1 QC", type = "error")
    } else if (!"Blank" %in% rv$sequence[[rv$activeFile]][, 1]) {
      showNotification("Data must have at least 1 Blank", type = "error")
    } else if (sum(rv$sequence[[rv$activeFile]][, 1] %in% "Name") != 1) {
      showNotification("Data must have exactly 1 \"Name\" column", type = "error")
    } else {
      sequence <- rv$sequence[[rv$activeFile]]
      data <- rv$data[[rv$activeFile]]
      
      filtered <- blankFiltration(data, sequence, input$signalStrength, input$keepIS)
      
      if(input$discardBlank) {
        filtered <- filtered[!sequence[, 1] %in% "Blank"]
        sequence <- sequence[!sequence[, 1] %in% "Blank", ]
      }
      
      rv$tmpData <- filtered
      rv$tmpSequence <- sequence
      
      updateSelectInput(session, "selectpca1", selected = "Unsaved data", choices = c("Unsaved data", rv$choices))
      output$dttable <- renderDataTable(rv$tmpData, rownames = FALSE, options = list(scrollX = TRUE, scrollY = "700px", pageLength = 20))
      sendSweetAlert(session, "Success", paste0(nrow(rv$data[[rv$activeFile]]) - nrow(rv$tmpData), " features removed"), type = "success")
    }
  })
  
  observeEvent(input$saveBF, {
    additionalInfo <- paste("Blank filtrated with signal strength above blank =", input$signalStrength)
    updateDataAndSequence("Blank filtrate first", input$newFileBF, paste("_", input$signalStrength, "xb"), additionalInfo)
  })
  
  
  ## IS normalization ##
  
  observeEvent(input$normalizeIS, {
    if (is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else if (sum(rv$sequence[[rv$activeFile]][, 1] %in% "Name") != 1) {
      showNotification("Data must have exactly 1 \"Name\" column", type = "error")
    } else if (is.null(input$isChoose)) {
      showNotification("No internal standards selected", type = "error")
    } else {
      sequence <- rv$sequence[[rv$activeFile]]
      data <- rv$data[[rv$activeFile]]
      
      normalized <- normalizationIS(data, sequence, input$isChoose, input$isMethod, input$normalizeQC)
      
      if(is.null(normalized)) {
        sendSweetAlert(session, "Error", "Internal standard normalization failed due to missing values in IS.", type = "error")
      }
      else {
        # Add isnorm column to sequence
        isColumn <- c("-", rep(NA, ncol(sequence) - 1))
        sequence <- rbind(sequence, isColumn)
        rownames(sequence)[nrow(sequence)] <- "isnorm"
        
        rv$tmpData <- normalized
        rv$tmpSequence <- sequence
        
        sendSweetAlert(session, title = "Success", text = paste0("Internal standards normalized with ", input$isMethod, " method"), type = "success")
        updateSelectInput(session, "selectpca1", selected = "Unsaved data", choices = c("Unsaved data", rv$choices))
        output$dttable <- renderDataTable(rv$tmpData, rownames = FALSE, options = list(scrollX = TRUE, scrollY = "700px", pageLength = 20))
      }
    }
  })
  
  observeEvent(input$saveIS, {
    additionalInfo <- paste("Internal standards normalized with", input$isMethod, "method")
    updateDataAndSequence("IS normalize first", input$newFileIS, "_is", additionalInfo)
  })
  
  observeEvent(input$removeIS, {
    if (is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else {
      data <- rv$data[[rv$activeFile]]
      sequence <- rv$sequence[[rv$activeFile]]
      toRemove <- data[sequence[, 1] %in% "Name"]
      data <- data[!grepl("\\(IS\\)", toupper(toRemove[ , 1])), ]
      rv$data[[rv$activeFile]] <- data
      updateCheckboxGroupInput(session, "isChoose", choices = character(0), selected = NULL)
    }
  })
  

  
  
  # ==============================================================================
  # SERVER: AQ logic
  # ==============================================================================
  
  # ------------------------------------------------------------------------------
  # UI builder for Absolute Quantification modal
  # ------------------------------------------------------------------------------
  absq_modal_body <- function() {
    tagList(
      div(
        class = "absq-modal-body",
        
        # 1. Settings -------------------------------------------------------------
        div(
          class = "absq-section",
          h4("1. Settings"),
          fluidRow(
            column(
              6,
              radioButtons(
                "absq_matrix_type", "Sample Matrix",
                choices  = c("Tissue (mg)", "Biofluid (µL)"),
                selected = "Tissue (mg)",
                width    = "100%"
              )
            ),
            column(
              6,
              checkboxInput(
                "absq_include_qc",
                "Include QC samples in checks",
                value = TRUE,
                width = "100%"
              )
            )
          )
        ),
        
        # 2. Readiness checks ----------------------------------------------------
        div(
          class = "absq-section",
          h4("2. Readiness Checks"),
          uiOutput("absq_readiness_ui")
        ),
        
        # 3. Internal standard spikes -------------------------------------------
        div(
          class = "absq-section",
          h4("3. Internal Standard Spikes"),
          
          fluidRow(
            column(
              6,
              selectInput(
                "absq_spike_unit",
                "Input Unit",
                choices  = c("pmol", "nmol"),
                selected = "pmol",
                width    = "100%"
              )
            ),
            column(
              6,
              div(
                class = "absq-help-text",
                "Double-click cells in the table to edit individual amounts."
              )
            )
          ),
          
          br(),
          
          # Auto-fill panel for spikes
          wellPanel(
            style = "padding: 10px; background-color: #fff; border: 1px solid #ddd;",
            p(
              style = "font-size: 0.9em; color: #666; margin-bottom: 5px;",
              tags$i(class = "fa fa-info-circle"),
              " Psst, if you have the same value for all of 'spiked amount', just auto fill here:"
            ),
            fluidRow(
              column(
                6,
                numericInput(
                  "absq_autofill_val",
                  "Auto-fill Amount:",
                  value = 0,
                  step  = 0.1,
                  width = "100%"
                )
              ),
              column(
                6,
                style = "margin-top: 25px;",
                actionButton(
                  "absq_autofill_btn",
                  "Apply to All Rows",
                  icon  = icon("arrow-down"),
                  class = "btn-warning",
                  width = "100%"
                )
              )
            )
          ),
          
          DT::DTOutput("absq_spike_table")
        ),
        
        # 4. Sample Amounts (Updated UI) ----------------------------------
        div(
          class = "absq-section",
          h4("4. Sample Amounts"),
          p(
            "Provide the sample mass / volume for each sample. ",
            "If available, values are pre-filled from the sequence file, ",
            "but you can override or enter them manually."
          ),
          
          wellPanel(
            style = "padding: 10px; background-color: #fff; border: 1px solid #ddd;",
            p(
              style = "font-size: 0.9em; color: #666; margin-bottom: 5px;",
              tags$i(class = "fa fa-info-circle"),
              " Bulk Actions:"
            ),
            fluidRow(
              # --- Existing Auto-fill Input ---
              column(
                4,
                numericInput(
                  "absq_amt_autofill_val",
                  "Auto-fill Value:",
                  value = NA,
                  step  = 0.1,
                  width = "100%"
                )
              ),
              # --- Existing Apply All Button ---
              column(
                4,
                style = "margin-top: 25px;",
                actionButton(
                  "absq_amt_autofill_btn",
                  "Apply to All",
                  icon  = icon("arrow-down"),
                  class = "btn-info",
                  width = "100%"
                )
              ),
              # --- NEW BUTTON: Impute Average ---
              column(
                4, 
                style = "margin-top: 25px;",
                tipify(
                  actionButton(
                    "absq_impute_avg_btn",
                    "Fill NAs with Avg",
                    icon  = icon("magic"),
                    class = "btn-success", # Green button to stand out
                    width = "100%"
                  ),
                  title = "Calculates average of existing values and fills empty cells only."
                )
              )
            )
          ),
          
          DT::DTOutput("absq_amount_table")
        ),
        
        # 5. Compute & results ---------------------------------------------------
        div(
          class = "absq-section",
          h4("5. Compute & Results"),
          
          selectInput(
            "absq_is_method",
            "IS Matching Strategy",
            choices  = c("Nearest RT", "Same lipid structure"),
            selected = "Nearest RT",
            width    = "50%"
          ),
          
          bsButton(
            "absq_compute",
            "Compute Absolute Quantification",
            style = "primary",
            width = "100%"
          ),
          
          tags$hr(),
          h5("Preview Results"),
          DT::DTOutput("absq_result_table_modal"),
          

          tags$hr(),
          checkboxInput(
            "absq_save_as_new",
            "Save as new dataset",
            value = TRUE,
            width = "100%"
          )
        )
      )
    )
  }
  
  # ==============================================================================
  # Absolute Quantification (AQ) – SERVER BLOCK
  # ==============================================================================

  # ---------------------------------
  # Helper functions
  # ---------------------------------
  
  # Bullet with green check / red cross for readiness UI
  absq_readiness_bullet <- function(ok, txt) {
    color <- if (ok) "#2e7d32" else "#c62828"
    icon  <- shiny::icon(if (ok) "check" else "times")
    
    shiny::tags$li(
      style = paste0("color:", color, "; font-weight:600;"),
      icon,
      shiny::span(style = "color:black; font-weight:normal; margin-left:4px;", txt)
    )
  }
  
  # Find an 'amount' column in sequence table (exact match preferred, then fuzzy)
  absq_find_amount_col <- function(seq_tbl) {
    exact <- which(tolower(colnames(seq_tbl)) == "amount")
    if (length(exact) >= 1) return(exact[1])
    
    fuzzy <- grep("amount", colnames(seq_tbl), ignore.case = TRUE)
    if (length(fuzzy) >= 1) return(fuzzy[1])
    
    NA_integer_
  }
  
  # Find RT column index, either via sequence labels or data column names
  absq_find_rt_col <- function(seq_tbl, d) {
    rt_from_seq <- which(seq_tbl[, 1] == "RT")
    if (length(rt_from_seq)) return(rt_from_seq[1])
    
    rt_from_data <- which(colnames(d) == "RT")
    if (length(rt_from_data)) return(rt_from_data[1])
    
    NA_integer_
  }
  
  # Choose IS index for each feature (Nearest RT / Same lipid structure)
  absq_choose_is_index <- function(d, seq_tbl, is_rows,
                                   method = c("Nearest RT", "Same lipid structure")) {
    method <- match.arg(method)
    
    rt_col_idx   <- absq_find_rt_col(seq_tbl, d)
    name_rows    <- which(seq_tbl[, 1] == "Name")
    name_col_idx <- if (length(name_rows)) name_rows[1] else 1
    
    n_feat <- nrow(d)
    
    # Base mapping: nearest RT
    if (!is.na(rt_col_idx) && length(is_rows) > 0) {
      feat_rts <- suppressWarnings(as.numeric(d[, rt_col_idx]))
      is_rts   <- suppressWarnings(as.numeric(d[is_rows, rt_col_idx]))
      
      nearest <- vapply(
        feat_rts,
        function(y) {
          if (is.na(y)) return(1L)
          which.min(abs(is_rts - y))
        },
        integer(1)
      )
    } else {
      nearest <- rep(1L, n_feat) # fallback
    }
    
    if (method == "Nearest RT") return(nearest)
    
    # Same lipid structure: match by lipid class prefix
    feat_names <- as.character(d[, name_col_idx])
    is_names   <- as.character(d[is_rows, name_col_idx])
    
    feat_class <- sub("^([A-Za-z]+).*", "\\1", feat_names)
    is_class   <- sub("^([A-Za-z]+).*", "\\1", is_names)
    
    chosen <- nearest
    
    if (!is.na(rt_col_idx) && length(is_rows) > 0) {
      is_rts   <- suppressWarnings(as.numeric(d[is_rows, rt_col_idx]))
      feat_rts <- suppressWarnings(as.numeric(d[, rt_col_idx]))
    }
    
    for (i in seq_len(n_feat)) {
      matches <- which(is_class == feat_class[i])
      if (length(matches) > 0) {
        if (!is.na(rt_col_idx)) {
          current_rt <- feat_rts[i]
          if (!is.na(current_rt)) {
            local_rts <- is_rts[matches]
            best_idx  <- which.min(abs(local_rts - current_rt))
            chosen[i] <- matches[best_idx]
          } else {
            chosen[i] <- matches[1]
          }
        } else {
          chosen[i] <- matches[1]
        }
      }
    }
    chosen
  }
  
  # Sticky footer for modal buttons
  sticky_footer <- function(...) {
    shiny::tagList(
      tags$div(
        ...,
        style = paste0(
          "position: fixed;",
          "bottom: 0;",
          "left: 0;",
          "width: 100%;",
          "padding: 10px 15px;",
          "border-top: 1px solid #e5e5e5;",
          "background-color: #f5f5f5;",
          "z-index: 1050;"
        )
      )
    )
  }
  
  # ------------------------------------------------------------------------------
  # Basic data access reactives
  # ------------------------------------------------------------------------------
  
  absq_data <- reactive({
    req(rv$activeFile)
    rv$data[[rv$activeFile]]
  })
  
  absq_seq <- reactive({
    req(rv$activeFile)
    rv$sequence[[rv$activeFile]]
  })
  
  # Which sample columns are “in play”
  absq_selected_sample_mask <- reactive({
    req(absq_seq(), !is.null(input$absq_include_qc))
    sel_labels <- if (isTRUE(input$absq_include_qc)) c("Sample", "QC") else "Sample"
    absq_seq()[, 1] %in% sel_labels
  })
  
  # Internal standards (rows + names)
  absq_is_parsed <- reactive({
    d <- absq_data()
    is_idx <- grep("\\(IS\\)", d[, 1], ignore.case = TRUE)
    if (length(is_idx) == 0) return(NULL)
    
    data.frame(
      IS_row  = is_idx,
      IS_name = d[is_idx, 1],
      stringsAsFactors = FALSE
    )
  })
  
  # ------------------------------------------------------------------------------
  # State objects
  # ------------------------------------------------------------------------------
  
  rv$absq_spikes       <- list()   # per-matrix spike tables
  rv$absq_result       <- NULL
  rv$absq_amounts_used <- NULL
  rv$absq_amounts      <- NULL     # editable sample amounts
  
  # ------------------------------------------------------------------------------
  # Auto-Initialization Logic (FIXED)
  # ------------------------------------------------------------------------------
  # ------------------------------------------------------------------------------
  # Auto-Initialization Logic (FIXED)
  # ------------------------------------------------------------------------------
  
  # This observer ensures rv$absq_amounts is ALWAYS populated correctly 
  # whenever the modal is open or sample selection changes.
  observe({
    req(absq_data(), absq_seq(), absq_selected_sample_mask())
    
    d   <- absq_data()
    seq <- absq_seq()
    
    mask        <- absq_selected_sample_mask()
    sample_cols <- which(mask)
    if (!length(sample_cols)) return()
    
    sample_ids <- colnames(d)[sample_cols]
    
    # 1. Check if the Sequence File actually has valid data
    seq_has_data <- FALSE
    amt_col_idx  <- absq_find_amount_col(seq)
    if (!is.na(amt_col_idx)) {
      # Check if there are non-NA values for the selected samples
      seq_vals <- suppressWarnings(as.numeric(seq[sample_ids, amt_col_idx]))
      if (any(!is.na(seq_vals))) seq_has_data <- TRUE
    }
    
    # 2. Check current internal table state
    # === THE FIX IS BELOW ===
    # We use isolate() so this observer does NOT trigger when the user edits the table
    curr <- isolate(rv$absq_amounts) 
    # ========================
    
    internal_has_nas <- FALSE
    if (!is.null(curr)) {
      if (any(is.na(curr$Amount))) internal_has_nas <- TRUE
    }
    
    # 3. Decision: Should we rebuild the internal table?
    rebuild <- FALSE
    if (is.null(curr)) {
      # Case A: Table doesn't exist yet -> Rebuild
      rebuild <- TRUE
    } else if (!identical(curr$Sample, sample_ids)) {
      # Case B: Samples selected have changed -> Rebuild
      rebuild <- TRUE
    } else if (internal_has_nas && seq_has_data) {
      # Case C: Internal table has NAs, but Sequence file HAS data.
      # This forces a sync to pull the values from the sequence file.
      rebuild <- TRUE
    }
    
    if (rebuild) {
      amt <- rep(NA_real_, length(sample_ids))
      if (!is.na(amt_col_idx)) {
        vals <- suppressWarnings(as.numeric(seq[sample_ids, amt_col_idx]))
        amt  <- vals
      }
      
      rv$absq_amounts <- data.frame(
        Sample = sample_ids,
        Amount = amt,
        stringsAsFactors = FALSE
      )
    }
  })
  
  # Check if sequence file has valid amounts (Status check)
  absq_amounts_ready <- reactive({
    req(absq_seq())
    seq <- absq_seq()
    has_amt_col <- "amount" %in% tolower(colnames(seq))
    if (!has_amt_col) return(FALSE)
    
    # Are there any non-NA values?
    amt_col <- absq_find_amount_col(seq)
    if (is.na(amt_col)) return(FALSE)
    
    # Check if at least one selected sample has a value
    mask <- tryCatch(absq_selected_sample_mask(), error = function(e) TRUE)
    if (is.logical(mask) && length(mask) == nrow(seq)) {
      # Use only selected samples for validity check
      vals <- seq[mask, amt_col]
    } else {
      vals <- seq[, amt_col]
    }
    
    any(!is.na(suppressWarnings(as.numeric(vals))))
  })
  
  # ------------------------------------------------------------------------------
  # Open modal
  # ------------------------------------------------------------------------------
  
  observeEvent(input$absq_open_modal, {
    # Open modal immediately
    showModal(
      modalDialog(
        title  = "Absolute Quantification",
        size   = "l",
        footer = sticky_footer(
          modalButton("Close window"),
          bsButton("absq_save", "Save & Apply",
                   style = "success", icon = icon("save"))
        ),
        absq_modal_body()
      )
    )
    
    # Reset result state
    rv$absq_result <- NULL
    shinyjs::disable("absq_save")
  })
  
  # ------------------------------------------------------------------------------
  # Readiness checks (depends on matrix type)
  # ------------------------------------------------------------------------------
  
  output$absq_readiness_ui <- renderUI({
    req(input$absq_matrix_type, absq_seq(), absq_data())
    
    seq     <- absq_seq()
    d       <- absq_data()
    is_info <- absq_is_parsed()
    
    has_amt_col <- "amount" %in% tolower(colnames(seq))
    
    # Check 1: Sequence has amounts?
    amt_seq_ok <- absq_amounts_ready()
    
    # Check 2: Manual input has amounts?
    amt_manual_ok <- !is.null(rv$absq_amounts) &&
      any(!is.na(suppressWarnings(as.numeric(rv$absq_amounts$Amount))))
    
    # Combined check
    amt_any_ok <- amt_seq_ok || amt_manual_ok
    
    has_is  <- !is.null(is_info) && nrow(is_info) > 0
    n_is    <- if (is.null(is_info)) 0 else nrow(is_info)
    
    has_rt  <- "RT" %in% seq[, 1] || "RT" %in% colnames(d)
    
    is_bio   <- grepl("Biofluid", input$absq_matrix_type, ignore.case = TRUE)
    unit_txt <- if (is_bio) "volume in µL" else "mass in mg"
    
    tags$ul(
      absq_readiness_bullet(
        has_amt_col,
        paste0("Sequence contains 'amount' column (", unit_txt, ")")
      ),
      absq_readiness_bullet(
        amt_any_ok,
        "Sample amounts available (from sequence or manual input)"
      ),
      absq_readiness_bullet(
        has_is,
        paste0("Internal Standards detected (", n_is, " found)")
      ),
      absq_readiness_bullet(
        has_rt,
        "Retention Time (RT) available"
      )
    )
  })
  
  # ------------------------------------------------------------------------------
  # Dynamic UI: Manual Sample Amounts
  # ------------------------------------------------------------------------------
  
  output$absq_manual_amounts_ui <- renderUI({
    # Only show this section if readiness check for amounts is NEGATIVE
    # (i.e. sequence doesn't have amounts)
    ready <- absq_amounts_ready()
    if (isTRUE(ready)) return(NULL) # Hide if we have amounts
    
    div(
      class = "absq-section",
      h4("Missing Sample Amounts"),
      p(
        "The sequence file does not contain sample amounts. ",
        "Please enter the sample mass / volume manually below."
      ),
      
      wellPanel(
        style = "padding: 10px; background-color: #fff; border: 1px solid #ddd;",
        p(
          style = "font-size: 0.9em; color: #666; margin-bottom: 5px;",
          tags$i(class = "fa fa-info-circle"),
          " If all samples use the same amount, you can auto-fill that value here:"
        ),
        fluidRow(
          column(
            6,
            numericInput(
              "absq_amt_autofill_val",
              "Auto-fill Spiked Amount:",
              value = NA,
              step  = 0.1,
              width = "100%"
            )
          ),
          column(
            6,
            style = "margin-top: 25px;",
            actionButton(
              "absq_amt_autofill_btn",
              "Apply to All Samples",
              icon  = icon("arrow-down"),
              class = "btn-info",
              width = "100%"
            )
          )
        )
      ),
      
      DT::DTOutput("absq_amount_table")
    )
  })
  
  
  # ------------------------------------------------------------------
  # NEW: Impute missing (NA) amounts with the average of existing ones
  # ------------------------------------------------------------------

  observeEvent(input$absq_impute_avg_btn, {
    req(rv$absq_amounts)
    
    # 1. Get current values
    df <- rv$absq_amounts
    vals <- suppressWarnings(as.numeric(df$Amount))
    
    # 2. Check if we have enough data to calculate an average
    valid_vals <- vals[!is.na(vals)]
    
    if (length(valid_vals) == 0) {
      showNotification("Cannot calculate average: No valid amounts entered yet.", type = "warning")
      return()
    }
    
    # 3. Identify missing indices
    missing_idx <- which(is.na(vals))
    
    if (length(missing_idx) == 0) {
      showNotification("No missing values (NA) found to fill.", type = "message")
      return()
    }
    
    # 4. Calculate Average and rounded
    avg_val <- mean(valid_vals)
    avg_display <- round(avg_val, 2)
    
    # 5. Update only the missing rows
    df$Amount[missing_idx] <- avg_display
    rv$absq_amounts <- df
    
    # 6. Success message
    msg <- paste0("Filled ", length(missing_idx), " missing samples with average (", avg_display, ")")
    
    # FIXED: Changed type="success" to type="message" to avoid crash
    showNotification(msg, type = "message", duration = 4) 
  })
  
  # ------------------------------------------------------------------------------
  # Spike tables per matrix type
  # ------------------------------------------------------------------------------
  
  absq_ensure_spike_table <- function() {
    info <- absq_is_parsed()
    key  <- isolate(input$absq_matrix_type)
    if (is.null(info) || is.null(key)) return()
    
    if (is.null(rv$absq_spikes[[key]])) {
      base_df <- data.frame(
        IS_row     = info$IS_row,
        IS_name    = info$IS_name,
        spike_pmol = 0,
        stringsAsFactors = FALSE
      )
      
      # copy from other matrix type if available
      other_keys <- setdiff(c("Tissue (mg)", "Biofluid (µL)"), key)
      donor <- NULL
      for (ok in other_keys) {
        if (!is.null(rv$absq_spikes[[ok]])) {
          donor <- rv$absq_spikes[[ok]]
          break
        }
      }
      if (!is.null(donor)) {
        merged <- merge(
          base_df,
          donor[, c("IS_row", "spike_pmol")],
          by = "IS_row", all.x = TRUE, suffixes = c("", ".donor")
        )
        base_df$spike_pmol <- ifelse(
          is.na(merged$spike_pmol.donor),
          base_df$spike_pmol,
          merged$spike_pmol.donor
        )
      }
      
      base_df <- base_df[order(base_df$IS_row), ]
      rv$absq_spikes[[key]] <- base_df
    }
  }
  
  observeEvent(list(absq_is_parsed(), input$absq_matrix_type), {
    req(absq_is_parsed(), input$absq_matrix_type)
    absq_ensure_spike_table()
  })
  
  absq_spike_display <- reactive({
    req(absq_seq(), absq_data(), absq_is_parsed(), input$absq_matrix_type)
    
    key <- input$absq_matrix_type
    absq_ensure_spike_table()
    df <- rv$absq_spikes[[key]]
    req(df)
    
    seq_tbl <- absq_seq()
    d       <- absq_data()
    
    rt_col_idx <- which(seq_tbl[, 1] == "RT")[1]
    if (is.na(rt_col_idx)) rt_col_idx <- which(colnames(d) == "RT")[1]
    
    rt_vals <- if (!is.na(rt_col_idx)) {
      round(as.numeric(d[df$IS_row, rt_col_idx]), 2)
    } else {
      rep(NA_real_, nrow(df))
    }
    
    unit_scale <- if (identical(input$absq_spike_unit, "nmol")) 1/1000 else 1
    col_name   <- paste0("Spiked Amount (", input$absq_spike_unit, ")")
    
    out <- data.frame(
      `IS row`  = df$IS_row,
      `IS name` = df$IS_name,
      `RT`      = rt_vals,
      check.names = FALSE
    )
    out[[col_name]] <- round(df$spike_pmol * unit_scale, 6)
    out
  })
  
  # When matrix type or spike unit changes, clear results + disable save
  observeEvent(list(input$absq_matrix_type, input$absq_spike_unit), {
    rv$absq_result <- NULL
    shinyjs::disable("absq_save")
  })
  
  # Auto-switch spike input unit based on matrix type
  observeEvent(input$absq_matrix_type, {
    req(input$absq_matrix_type)
    if (grepl("Biofluid", input$absq_matrix_type)) {
      updateSelectInput(session, "absq_spike_unit", selected = "pmol")
    } else {
      updateSelectInput(session, "absq_spike_unit", selected = "nmol")
    }
  })
  
  # Auto-fill spike amounts
  observeEvent(input$absq_autofill_btn, {
    req(input$absq_matrix_type)
    key <- input$absq_matrix_type
    absq_ensure_spike_table()
    req(rv$absq_spikes[[key]])
    
    val <- input$absq_autofill_val
    if (is.na(val)) {
      showNotification("Please enter a valid numeric amount.", type = "warning")
      return()
    }
    
    unit_scale <- if (identical(input$absq_spike_unit, "nmol")) 1000 else 1
    fill_pmol  <- val * unit_scale
    
    rv$absq_spikes[[key]]$spike_pmol <- fill_pmol
    showNotification("All spike amounts updated for this matrix type.", type = "message")
  })
  
  output$absq_spike_table <- DT::renderDT({
    req(absq_spike_display())
    DT::datatable(
      absq_spike_display(),
      editable = list(
        target  = "cell",
        disable = list(columns = 0:2)
      ),
      options   = list(pageLength = 10, dom = "t", scrollX = FALSE),
      selection = "none",
      rownames  = FALSE
    )
  })
  
  observeEvent(input$absq_spike_table_cell_edit, {
    info <- input$absq_spike_table_cell_edit
    req(info, input$absq_matrix_type)
    
    key <- input$absq_matrix_type
    absq_ensure_spike_table()
    req(rv$absq_spikes[[key]])
    
    val <- suppressWarnings(as.numeric(info$value))
    if (is.na(val)) return()
    
    unit_scale <- if (identical(input$absq_spike_unit, "nmol")) 1000 else 1
    
    disp    <- absq_spike_display()
    is_row  <- disp[info$row, "IS row"]
    idx_spk <- match(is_row, rv$absq_spikes[[key]]$IS_row)
    if (is.na(idx_spk)) return()
    
    rv$absq_spikes[[key]]$spike_pmol[idx_spk] <- val * unit_scale
  })
  
  # ------------------------------------------------------------------------------
  # Sample amounts table (manual / fallback)
  # ------------------------------------------------------------------------------
  
  absq_amount_display <- reactive({
    # NOTE: We use req(rv$absq_amounts) here.
    # Since we added the observer to auto-init rv$absq_amounts, this should now be safe.
    req(rv$absq_amounts, input$absq_matrix_type)
    
    df <- rv$absq_amounts
    
    is_bio   <- grepl("Biofluid", input$absq_matrix_type, ignore.case = TRUE)
    unit_den <- if (is_bio) "\u00B5L" else "mg"
    
    df$Unit <- unit_den
    df
  })
  
  output$absq_amount_table <- DT::renderDT({
    req(absq_amount_display())
    
    DT::datatable(
      absq_amount_display(),
      editable = list(
        target  = "cell",
        disable = list(columns = c(0, 2))  # Sample + Unit read-only
      ),
      selection = "none",
      rownames  = FALSE,
      options   = list(
        dom            = "t",      # Only show table (no search box/info text)
        scrollY        = "400px",  # <--- Fixes height & enables vertical scrolling
        scrollCollapse = TRUE,     # <--- Nice formatting if list is short
        paging         = FALSE     # <--- Disables pagination (shows ALL rows)
      )
    )
  })
  
  observeEvent(input$absq_amt_autofill_btn, {
    req(rv$absq_amounts)
    
    val <- input$absq_amt_autofill_val
    if (is.null(val) || is.na(val)) {
      showNotification("Please enter a valid amount to auto-fill.", type = "warning")
      return()
    }
    
    rv$absq_amounts$Amount <- as.numeric(val)
  })
  
  observeEvent(input$absq_amount_table_cell_edit, {
    info <- input$absq_amount_table_cell_edit
    req(info, rv$absq_amounts)
    
    row   <- info$row
    value <- suppressWarnings(as.numeric(info$value))
    if (is.na(value)) return()
    
    rv$absq_amounts$Amount[row] <- value
  })
  
  # ------------------------------------------------------------------------------
  # Compute absolute amounts
  # ------------------------------------------------------------------------------
  
  observeEvent(input$absq_compute, {
    req(input$absq_matrix_type, absq_seq(), absq_data(), absq_is_parsed())
    
    key <- input$absq_matrix_type
    absq_ensure_spike_table()
    spikes <- rv$absq_spikes[[key]]
    req(spikes)
    
    d   <- absq_data()
    seq <- absq_seq()
    
    # 1) sample columns
    mask        <- absq_selected_sample_mask()
    sample_cols <- which(mask)
    req(length(sample_cols) > 0)
    sample_ids  <- colnames(d)[sample_cols]
    
    # 2) amounts from manual/auto-filled table
    # NOTE: Even if the manual table is hidden, rv$absq_amounts exists and holds the values.
    
    if (is.null(rv$absq_amounts)) {
      showNotification(
        "Internal Error: Sample amounts table is not initialized.",
        type = "error"
      )
      return()
    }
    
    amt_tbl <- rv$absq_amounts
    
    # Check synchronization
    if (!all(sample_ids %in% amt_tbl$Sample)) {
      showNotification(
        "Sample amounts are out of sync. Please close and reopen the window.",
        type = "error"
      )
      return()
    }
    
    idx     <- match(sample_ids, amt_tbl$Sample)
    raw_amt <- suppressWarnings(as.numeric(amt_tbl$Amount[idx]))
    
    # Validation: Do we have valid amounts?
    if (any(is.na(raw_amt))) {
      showNotification(
        "Some sample amounts are missing (NA). Please check the 'Readiness' or 'Manual Amounts' section.",
        type = "error"
      )
      return()
    }
    
    is_bio   <- grepl("Biofluid", key, ignore.case = TRUE)
    unit_den <- if (is_bio) "\u00B5L" else "mg"
    unit_lbl <- paste0("pmol/", unit_den)
    
    rv$absq_amounts_used <- data.frame(
      Sample = sample_ids,
      Amount = raw_amt,
      Unit   = unit_den,
      stringsAsFactors = FALSE
    )
    
    # 3) match IS rows
    is_rows <- spikes$IS_row
    is_map  <- absq_choose_is_index(d, seq, is_rows, method = input$absq_is_method)
    
    # 4) math
    raw_int <- d[, sample_cols, drop = FALSE]
    is_int  <- d[is_rows[is_map], sample_cols, drop = FALSE]
    
    spike_amt_pmol <- spikes$spike_pmol[is_map]  # base = pmol
    
    eps       <- 1e-12
    res       <- (raw_int / pmax(is_int, eps)) * spike_amt_pmol
    res_final <- sweep(res, 2, raw_amt, "/")  # divide by mass/volume
    
    # 5) preview table
    name_row_idx <- which(seq[, 1] == "Name")[1]
    if (is.na(name_row_idx)) name_row_idx <- 1
    
    compounds  <- d[, name_row_idx]
    is_used_nm <- d[is_rows[is_map], name_row_idx]
    
    preview_df <- data.frame(
      Compound  = compounds,
      `IS used` = is_used_nm,
      Units     = unit_lbl,
      check.names = FALSE
    )
    preview_df <- cbind(preview_df, as.data.frame(res_final))
    
    rv$absq_result <- preview_df
    showNotification(paste("Absolute amounts calculated in", unit_lbl), type = "message")
    shinyjs::enable("absq_save")
  })
  
  # ------------------------------------------------------------------------------
  # Render result tables
  # ------------------------------------------------------------------------------
  
  output$absq_result_table_modal <- DT::renderDT({
    req(rv$absq_result)
    DT::datatable(
      rv$absq_result,
      options = list(pageLength = 10, scrollX = TRUE),
      rownames = FALSE
    )
  })
  
  output$absq_amounts_table_modal <- DT::renderDT({
    req(rv$absq_amounts_used)
    DT::datatable(
      rv$absq_amounts_used,
      options = list(pageLength = 10, dom = "t"),
      rownames = FALSE
    )
  })
  
  # ------------------------------------------------------------------------------
  # Save back to dataset
  # ------------------------------------------------------------------------------
  
  observeEvent(input$absq_save, {
    req(rv$absq_result, absq_data(), absq_seq(), input$absq_matrix_type)
    
    d   <- absq_data()
    res <- rv$absq_result
    
    meta_cols       <- c("Compound", "IS used", "Units")
    sample_cols_res <- setdiff(colnames(res), meta_cols)
    
    common <- intersect(colnames(d), sample_cols_res)
    if (!length(common)) {
      showNotification(
        "No matching sample columns between data and AQ result.",
        type = "error"
      )
      return()
    }
    
    d_out  <- d
    idx_d  <- match(common, colnames(d))
    idx_res <- match(common, colnames(res))
    d_out[, idx_d] <- as.matrix(res[, idx_res, drop = FALSE])
    
    is_bio   <- grepl("Biofluid", input$absq_matrix_type, ignore.case = TRUE)
    unit_den <- if (is_bio) "uL" else "mg"
    suffix   <- paste0("_AbsQ_", unit_den)
    info     <- paste0("Absolute Quant (", input$absq_is_method, ", ", input$absq_spike_unit, ")")
    
    rv$tmpData     <- d_out
    rv$tmpSequence <- absq_seq()
    
    updateDataAndSequence(
      "Absolute Quantification Saved",
      isTRUE(input$absq_save_as_new),
      suffix,
      info
    )
    
    removeModal()
  })
  
  
  
  
  ## Missing value filtration ##
  
  observeEvent(input$runFilterNA, {
    if(is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else {
      sequence <- rv$sequence[[rv$activeFile]]
      method <- input$filterNAmethod
      if(("in group" %in% method) & !any(complete.cases(sequence[, 4]))) {
        sendSweetAlert(session, "Error!", "Group information needed.", type = "error")
      }
      else if(is.null(method)) {
        sendSweetAlert(session, "Error!", "No method selected.", type = "error")
      }
      else {
        mvf_dat <- cutoffrm(rv$data[[rv$activeFile]], sequence, input$cutoffNAs, method)
        rv$tmpData <- mvf_dat
        rv$tmpSequence <- sequence
        updateSelectInput(session, "selectpca1", selected = "Unsaved data", choices = c("Unsaved data", rv$choices))
        output$dttable <- renderDataTable(rv$tmpData, rownames = FALSE, options = list(scrollX = TRUE, scrollY = "700px", pageLength = 20))
        sendSweetAlert(
          title = "Success",
          text = paste0(nrow(rv$data[[rv$activeFile]]) - nrow(rv$tmpData), " feature(s) removed"),
          type = "success"
        )
      }
    }
  })
  
  observeEvent(input$saveFilterNA, {
    additionalInfo <- paste(
      "Missing value filtration using",
      input$cutoffNAs,
      "% as threshold and method -",
      paste(input$filterNAmethod, collapse=", ")
    )
    updateDataAndSequence("Filtrate first", input$mvf_newsave, "_mvr", additionalInfo)
  })
  
  
  ## Imputation ##
  
  observeEvent(input$runImputation, {
    if (is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else if (sum(rv$sequence[[rv$activeFile]][, 1] %in% "Sample") < 1) {
      showNotification("Data must have at least one Sample", type = "error")
    } else {
      data <- rv$data[[rv$activeFile]]
      sequence <- rv$sequence[[rv$activeFile]]
      imputed <- imputation(data, sequence, input$imputationMethod, input$imputationMinX, input$imp_onlyQC, input$remainingNAs)
      
      rv$tmpData <- imputed
      rv$tmpSequence <- sequence
      
      updateSelectInput(session, "selectpca1", selected = "Unsaved data", choices = c("Unsaved data", rv$choices))
      output$dttable <- renderDataTable(rv$tmpData, rownames = FALSE, options = list(scrollX = TRUE, scrollY = "700px", pageLength = 20))
      sendSweetAlert(
        title = "Success",
        text = paste0(sum(is.na(rv$data[[rv$activeFile]]) | rv$data[[rv$activeFile]] == 0) - sum(is.na(rv$tmpData) | rv$tmpData == 0), " missing values were imputed."),
        type = "success"
      )
    }
  })
  
  observeEvent(list(input$imputationMethod, input$remainingNAs), {
    if (input$imputationMethod == "KNN") {
      hide("imp_minx_hide")
      hide("imp_remaining_hide")
    } else {
      show("imp_remaining_hide")
    }
    
    if (input$imputationMethod == "Min/X" || input$remainingNAs == "Min/X") {
      show("imp_minx_hide")
    } else {
      hide("imp_minx_hide")
    }
  })
  
  observeEvent(input$saveImputation, {
    additionalInfo <- paste("Missing values imputation with", input$imputationMethod)
    updateDataAndSequence("Impute first", input$newFileImp, "_imp", additionalInfo)
  })
  
  
  ## Drift correction ##
  
  # observeEvent(input$driftMethod, {
  #   if (input$driftMethod == "QC-RFSC (random forrest)") {
  #     hide("dc_qcspan_hide")
  #     hide("dc_degree_hide")
  #     show("dc_ntree_hide")
  #   } else {
  #     hide("dc_ntree_hide")
  #     show("dc_qcspan_hide")
  #     show("dc_degree_hide")
  #   }
  # })
  
  observeEvent(input$runDrift, {
    if (is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else if (is.null(rv$sequence[[rv$activeFile]])) { #TODO remove? sequence is never NULL
      showNotification("No sequence file", type = "error")
    } else if (all(is.na(rv$sequence[[rv$activeFile]][, 'order']))) {
      showNotification("No order information, upload sequence", type = "error")
    } else {
      data <- rv$data[[rv$activeFile]]
      sequence <- rv$sequence[[rv$activeFile]]  
      dat_qc <- data[, sequence[, 1] %in% "QC"]
      
      if(any(colSums(!is.na(dat_qc)) != nrow(dat_qc))) {
        sendSweetAlert(session = session, title = "Error", text = "QCs cannot have missing values.", type = "error")
      }
      else {
        corrected <- driftCorrection(data, sequence, input$driftMethod, input$driftTrees, input$driftDegree, input$driftQCspan)
        
        rv$tmpData <- corrected
        rv$tmpSequence <- sequence
        
        updateSelectInput(session, "selectpca1", selected = "Unsaved data", choices = c("Unsaved data", rv$choices))
        output$dttable <- renderDataTable(rv$tmpData, rownames = FALSE, options = list(scrollX = TRUE, scrollY = "700px", pageLength = 20))
      }
    }
  })
  
  observeEvent(input$saveDrift, {
    additionalInfo <- paste(
      "Drift correction applied using method: ", input$driftMethod,
      "with ", input$driftTrees, " trees."
    )
    updateDataAndSequence("Drift correct first", input$newFileDrift, "_dc", additionalInfo)
  })
  
  
  ## Merge datasets ##
  
  observeEvent(input$editRankings, {
    showModal(
      modalDialog(
        title = "Change the priority of annotations", size = "s", easyClose = TRUE,
        footer = list(actionButton("md_edit_rankings", "Save edits"), modalButton("Dismiss")),
        lapply(1:10, function(x) {
          fluidRow(
            column(
              width = 8,
              textInput(paste0("md_rankings_text", x), NULL, value = rankings_merge[x, 1], placeholder = "Empty")
            ),
            column(
              width = 4,
              numericInput(paste0("md_rankings_prio", x), NULL, value = rankings_merge[x, 2], min = 0, max = 10)
            ),
          )
        })
      )
    )
  })
  
  observeEvent(input$md_edit_rankings, {
    sapply(1:10, function(x) {
      rankings_merge[x, 1] <<- toupper(input[[paste0("md_rankings_text", x)]])
      rankings_merge[x, 2] <<- input[[paste0("md_rankings_prio", x)]]
    })
    removeModal()
  })
  
  observeEvent(input$mergeDatasets, {
    if (is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else {
      activeSequence <- rv$sequence[[rv$activeFile]]
      activeDataset <- rv$data[[rv$activeFile]]
      selected <- which(rv$choices %in% input$mergeFile)
      if(is.null(selected)) {
        showNotification("No file selected", type = "error")
      } else {
        sequenceToMerge <- rv$sequence[[selected]]
        datasetToMerge <- rv$data[[selected]]
        
        if(names(rv$data)[rv$activeFile] == names(rv$data)[selected]) {
          showModal(
            modalDialog(
              title = "Do you want to merge a dataset with itself?", size = "m",
              footer = list(actionButton("mergeSameFile", "Yes"), modalButton("Cancel"))
            )
          )
        } else {
          userConfirmation(TRUE)
        }
      }
    }
  })
  
  observeEvent(input$mergeSameFile, {
    userConfirmation(TRUE)
    removeModal()
  })
  
  observeEvent(userConfirmation(), {
    if(userConfirmation()) {
      activeSequence <- rv$sequence[[rv$activeFile]]
      activeDataset <- rv$data[[rv$activeFile]]
      selected <- which(rv$choices %in% input$mergeFile)
      sequenceToMerge <- rv$sequence[[selected]]
      datasetToMerge <- rv$data[[selected]]
      if (sum(activeSequence[, 1] %in% c("Adduct_pos", "Adduct_neg")) != 1 || sum(sequenceToMerge[, 1] %in% c("Adduct_pos", "Adduct_neg")) != 1) {
        sendSweetAlert(session = session, title = "Error", text = "Each dataset must contain exactly one adduct column labeled in the sequence file.", type = "error")
      } else if (ncol(activeDataset) != ncol(datasetToMerge)) {
        sendSweetAlert(session = session, title = "Error", text = "Datasets must have the same number of columns", type = "error")
      } else {
        mergedDatasets <<- mergeDatasets(activeDataset, activeSequence,
                                         datasetToMerge, sequenceToMerge, input$merge_ppm, input$merge_rt)
        clustn <- data.frame(table(mergedDatasets$mergeID))
        dub_clust <- clustn[clustn$Freq > 1, ]
        dub_dat <- mergedDatasets[mergedDatasets$mergeID %in% dub_clust[, 1], ]
        dub_qc <- dub_dat[, activeSequence[, 1] %in% "QC"]
        cov <- cv(dub_qc)
        nclust <- sapply(dub_dat$mergeID, function(x) {
          table(dub_dat$mergeID)[names(table(dub_dat$mergeID)) == x]
        })
        colnames(dub_dat)[activeSequence[, 1] %in% c("Adduct_pos", "Adduct_neg")] <- "adduct"
        out_dub <- data.frame(
          "nClust" = nclust,
          "Cluster_ID" = dub_dat$mergeID,
          "Ion_mode" = dub_dat$ionmode,
          "Adductor" = dub_dat$adduct,
          "Name" = dub_dat[, which(activeSequence[, 1] %in% "Name")],
          "RT" = dub_dat[, which(activeSequence[, 1] %in% "RT")],
          "Mass" = dub_dat[, which(activeSequence[, 1] %in% "Mass")],
          "CV" = cov
        )
        out_dub <- out_dub[order(out_dub[, 1], out_dub[, 2], decreasing = T), ]
        md_dup <<- out_dub
        cluster_ends <- which(!duplicated(out_dub[, 2]))
        output$md_modal_dt <- renderDataTable({
          datatable(out_dub,
                    rownames = F,
                    options = list(dom = "t", autowidth = T, paging = F),
                    selection = list(selected = finddup(out_dub, rankings_merge))
          ) %>% formatStyle(1:8, `border-top` = styleRow(cluster_ends, "solid 2px"))
        },
        server = T
        )
        userConfirmation(FALSE)
        showModal(
          modalDialog(
            title = "Select features to keep", size = "l",
            p(paste0(length(unique(dub_dat$mergeID))), " duplicate clusters found, of those ", paste0(length(unique(out_dub[out_dub[, 1] > 2, ][, 2]))), " consists of more than 2 features."),
            DTOutput("md_modal_dt"),
            footer = list(actionButton("confirmMerging", "Remove duplicates"), modalButton("Dismiss"))
          )
        )
      }
    }
  })
  
  observeEvent(input$confirmMerging, {
    duplicates <- as.numeric(rownames(md_dup[-input$md_modal_dt_rows_selected, ]))
    merged <<- mergedDatasets[-duplicates, ]
    output$dttable <- renderDataTable(merged, rownames = F, options = list(scrollX = TRUE, scrollY = "700px", pageLength = 20))
    removeModal()
    confirmSweetAlert(session, inputId = "newFileMerge", title = "Merge complete", text = "Save as new file?", btn_labels = c("No", "Yes"), type = "success")
  })
  
  observeEvent(input$newFileMerge, {
    if (isTRUE(input$newFileMerge)) {
      rv$data[[length(rv$data) + 1]] <- merged[, seq(ncol(merged) - 2)]
      rv$sequence[[length(rv$sequence) + 1]] <- rv$sequence[[rv$activeFile]]
      names(rv$data)[length(rv$data)] <- paste0(names(rv$data)[rv$activeFile], "_merged")
      initializeVariables()
    } else if (isFALSE(input$newFileMerge)) {
      rv$data[[rv$activeFile]] <- merged[, seq(ncol(merged) - 2)]
      names(rv$data)[rv$activeFile] <- paste0(names(rv$data)[rv$activeFile], "_merged")
    }
    rv$info[length(rv$data)] <- paste(ifelse(is.na(rv$info[rv$activeFile]), "", rv$info[rv$activeFile]), "Positive and negative mode merged: M/z tolerance ppm", input$merge_ppm, "and RT tolerance", input$merge_rt, "\n")
    rv$choices <- paste(1:length(rv$data), ": ", names(rv$data))
  })
  
  
  ## Principal Component Analysis ##
  #TODO
  observeEvent(input$run_pca1, {
    if (!is.null(rv$activeFile)) {
      if (input$selectpca1 == "Unsaved data") {
        data <- rv$tmpData
        seq <- rv$tmpSequence
      } else {
        selectchoices <- paste(seq_along(rv$data), ": ", names(rv$data))
        sd <- which(rv$choices %in% input$selectpca1)
        data <- rv$data[[sd]]
        seq <- rv$sequence[[sd]]
      }
      if ("Sample" %in% seq[, 1]) {
        if(any(seq[, 1] %in% "QC"))
          seq[seq[, 1] %in% "QC", ][, 4] <- "QC"
        
        sdata <- data[seq[, 1] %in% c("Sample", "QC")]
        sgroup <- seq[seq[, 1] %in% c("Sample", "QC"), ][, 4]
        pca <- pcaplot(sdata, sgroup, input$pca1_islog)
        output$plotpca1 <- renderPlotly(pca)
        
        if (sum(seq[, 1] %in% "QC") > 0) {
          qccv <- paste0("CV in QC samples: ", round(cvmean(data[seq[, 1] %in% "QC"]), 2), "</br>")
        } else {
          qccv <- "No QC in dataset </br>"
        }
        sgroup <- sgroup[sgroup != "QC"]
        if (sum(!is.na(sgroup)) > 0) {
          groupcv <- sapply(sort(unique(sgroup)), function(x) {
            round(cvmean(sdata[, sgroup %in% x]), 2)
          })
          groupcv <- sapply(seq_along(groupcv), function(x) {
            paste0("CV in group ", sort(unique(sgroup))[x], ": ", groupcv[x], "</br>")
          })
        } else {
          groupcv <- NULL
        }
        text <- c(qccv, groupcv)
        output$pca1Details <- renderUI({
          HTML(text)
        })
      }
    }
  })
  
  observeEvent(input$run_pca2, {
    selectchoices <- paste(seq_along(rv$data), ": ", names(rv$data))
    sd <- which(rv$choices %in% input$selectpca2)
    if ("Sample" %in% rv$sequence[[sd]][, 1]) {
      data <- rv$data[[sd]]
      seq <- rv$sequence[[sd]]
      shinyCatch(
        seq[seq[, 1] %in% "QC", ][, 4] <- "QC",
        blocking_level = 'message',
        shiny = FALSE
      )
      
      sdata <- data[seq[, 1] %in% c("Sample", "QC")]
      sgroup <- seq[seq[, 1] %in% c("Sample", "QC"), ][, 4]
      pca <- pcaplot(sdata, sgroup, input$pca2_islog)
      output$plotpca2 <- renderPlotly(pca)
      
      if (sum(seq$labels %in% "QC") > 0) {
        qccv <- paste0("CV in QC samples: ", round(cvmean(data[seq[, 1] %in% "QC"]), 2), "</br>")
      } else {
        qccv <- "No QC in dataset </br>"
      }
      sgroup <- sgroup[sgroup != "QC"]
      if (sum(!is.na(sgroup)) > 0) {
        groupcv <- sapply(sort(unique(sgroup)), function(x) {
          round(cvmean(sdata[sgroup %in% x]), 2)
        })
        groupcv <- sapply(seq_along(groupcv), function(x) {
          paste0("CV in group ", sort(unique(sgroup))[x], ": ", groupcv[x], "</br>")
        })
      } else {
        groupcv <- NULL
      }
      text <- c(qccv, groupcv)
      output$pca2Details <- renderUI({
        HTML(text)
      })
    }
  })
  
  observeEvent(input$select_boxplot_1, { #TODO which rv choices -> function
    data <- rv$data[[which(rv$choices %in% input$select_boxplot_1)]]
    sequence <- rv$sequence[[which(rv$choices %in% input$select_boxplot_1)]]
    group <- input$select_boxplot_1_group
    data <- data[sequence[, 1] %in% "Sample" & sequence[, 4] %in% group]
    output$boxplot_1 <- renderPlot({
      boxplot(log2(data), main = input$select_boxplot_1, xlab = "Analyte", ylab = "Intensity")
    })
  }, ignoreInit = TRUE)
  
  observeEvent(input$drift_1, {
    rv$drift_plot_select <- 1
  })
  
  observeEvent(input$drift_2, {
    rv$drift_plot_select <- 2
  })
  
  observeEvent(input$drift_3, {
    rv$drift_plot_select <- 3
  })
  
  output$drift_ui <- renderUI({
    box(
      width = NULL,
      if (is.null(rv$activeFile)) {
        p("No data")
      } else if (input$drift_select != "None" && nrow(rv$data[[rv$activeFile]]) != nrow(rv$data[[which(rv$choices %in% input$drift_select)]])) {
        p("Not able to compare the selected datasets")
      } else if (input$drift_select == "None" && rv$drift_plot_select == 2) {
        p("Need dataset to compare with")
      } else if (is.null(input$dt_drift_panel_rows_selected) && rv$drift_plot_select == 1) {
        p("Select feature to plot")
      } else if (rv$drift_plot_select == 1) {
        lapply(seq_along(input$dt_drift_panel_rows_selected), function(i) {
          fluidRow(
            column(6, plotOutput(paste0("driftplotoutput", i), height = 280, width = "100%")),
            column(6, plotOutput(paste0("driftplotoutput2", i), height = 280, width = "100%"))
          )
        })
      } else if (rv$drift_plot_select == 2) {
        fluidRow(column(12, plotOutput("cvscatterplot", height = 600, width = "100%")))
      } else {
        p("Nothing here yet")
      }
    )
  })
  
  output$boxplot_ui <- renderUI({
    box(
      width = NULL,
      if (is.null(rv$activeFile)) {
        p("No data")
      } else if (is.null(input$dt_boxplot_panel_rows_selected)) {
        p("Select feature to plot")
      } else {
        lapply(seq_along(input$dt_boxplot_panel_rows_selected), function(i) {
          fluidRow(column(12, plotOutput(paste0("boxplotoutput", i), height = 280, width = "100%")))
        })
      }
    )
  })
  
  observe({
    if (length(input$dt_drift_panel_rows_selected) == 0 && rv$drift_plot_select == 1) {
      output$driftplotoutput1 <- renderPlot({
        NULL
      })
      output$driftplotoutput21 <- renderPlot({
        NULL
      })
    } else if (rv$drift_plot_select == 1) {
      for (i in 1:(length(input$dt_drift_panel_rows_selected) + 1)) {
        output[[paste0("driftplotoutput", i)]] <- renderPlot({
          NULL
        })
        output[[paste0("driftplotoutput2", i)]] <- renderPlot({
          NULL
        })
      }
      for (i in seq_along(input$dt_drift_panel_rows_selected)) {
        local({
          my_i <- i
          output[[paste0("driftplotoutput", my_i)]] <- renderPlot({
            driftplot(
              data = rv$data[[rv$activeFile]][input$dt_drift_panel_rows_selected[my_i], ],
              seq = rv$sequence[[rv$activeFile]]
            )
          })
        })
        if (input$drift_select != "None") {
          local({
            my_i <- i
            output[[paste0("driftplotoutput2", my_i)]] <- renderPlot({
              driftplot(
                data = rv$data[[which(rv$choices %in% input$drift_select)]][input$dt_drift_panel_rows_selected[my_i], ],
                seq = rv$sequence[[rv$activeFile]]
              )
            })
          })
        }
      }
    } else if (rv$drift_plot_select == 2) {
      output$cvscatterplot <- renderPlot({
        cvscatterplot(
          data = rv$data[[rv$activeFile]],
          data2 = rv$data[[which(rv$choices %in% input$drift_select)]],
          seq = rv$sequence[[rv$activeFile]],
          name1 = names(rv$data)[rv$activeFile],
          name2 = names(rv$data)[which(rv$choices %in% input$drift_select)]
        )
      })
    }
  })
  
  observe({
    if (length(input$dt_boxplot_panel_rows_selected > 0)) {
      for (i in seq_along(input$dt_boxplot_panel_rows_selected)) {
        local({
          my_i <- i
          output[[paste0("boxplotoutput", my_i)]] <- renderPlot({
            myboxplot(
              data = rv$data[[rv$activeFile]][input$dt_boxplot_panel_rows_selected[my_i], ],
              seq = rv$sequence[[rv$activeFile]],
              log = input$bloxplot_log,
              ylog = input$bloxplot_ylog
            )
          })
        })
      }
    }
  })
  
  observe({ 
    if (!is.null(rv$activeFile)) {
      seq <- rv$sequence[[rv$activeFile]]
      dat <- rv$data[[rv$activeFile]]
      blank_mv <- sum(is.na(dat[seq[, 1] %in% "Blank"])) +
        sum(dat[seq[, 1] %in% "Blank"] == 0, na.rm = TRUE)
      qc_mv <- sum(is.na(dat[seq[, 1] %in% "QC"])) +
        sum(dat[seq[, 1] %in% "QC"] == 0, na.rm = TRUE)
      sample_mv <- sum(is.na(dat[seq[, 1] %in% "Sample"])) +
        sum(dat[seq[, 1] %in% "Sample"] == 0, na.rm = TRUE)
      
      sdata <- dat[seq[, 1] %in% "Sample"]
      sgroup <- seq[seq[, 1] %in% "Sample", ][, 4]
      
      if (sum(seq$labels %in% "QC") > 0) {
        qccv <- paste0("CV in QC samples: ",
                       round(cvmean(dat[seq[, 1] %in% "QC"]), 2), "</br>")
      } else {
        qccv <- "No QC in dataset </br>"
      }
      
      if (sum(!is.na(sgroup)) > 0) {
        groupcv <- sapply(sort(unique(sgroup)), function(x) {
          round(cvmean(sdata[sgroup %in% x]), 2)
        })
        groupcv <- sapply(seq_along(groupcv), function(x) {
          paste0("CV in group ", sort(unique(sgroup))[x], ": ", groupcv[x], "</br>")
        })
      } else {
        groupcv <- NULL
      }
      text <- c(qccv, groupcv)
      output$title <- renderText({
        HTML("<h3>", names(rv$data)[rv$activeFile], "</h3>")
      })
      output$info_ui <- renderUI({
        HTML(nrow(dat) - 1, " features.<br>", ncol(dat[seq[, 1] %in% "Sample"]), " samples.<br>", ncol(dat[seq[, 1] %in% "QC"]), " QC samples.<br>", ncol(dat[seq[, 1] %in% "Blank"]), " Blank samples.<br>", "<br>", sample_mv, " missing values in Samples<br>", qc_mv, " missing values in QC samples<br>", blank_mv, " missing values in Blank samples<br><br>")
      })
      output$cvinfo_ui <- renderUI({
        HTML(text)
      })
      
      
      # Update statistics select input options
      groups <- na.omit(seq[, 'group'])
      time <- na.omit(seq[, 'time'])
      
      group_inputs <- c("group1", "group2", "group1_time", "group2_time", "group1_polystest", "group2_polystest")
      for (x in group_inputs) {
        updateSelectInput(session, x, label = NULL, choices = groups)
      }
      
      time_inputs <- c("time1_time", "time2_time", "time1_polystest", "time2_polystest")
      for (x in time_inputs) {
        updateSelectInput(session, x, label = NULL, choices = time, selected = "")
      }
    }
  })
  
  
  ## Normalization ##
  
  observeEvent(input$normalize, {
    if (is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else if(input$normMethod == "QC (PQN)" & sum(rv$sequence[[rv$activeFile]][, 1] %in% "QC") == 0) {
      sendSweetAlert(session = session, title = "Error", text = "No QC samples in dataset.", type = "error")
    } else if(input$normMethod == "Sample amount" & sum(complete.cases(rv$sequence[[rv$activeFile]][, 'amount'])) == 0) {
      sendSweetAlert(session = session, title = "Error", text = "No sample amount information in dataset.", type = "error")
    } else {
      data <- rv$data[[rv$activeFile]]
      sequence <- rv$sequence[[rv$activeFile]]
      qualityControls <- data[, sequence[, 1] %in% "QC"] 
      
      normalizedData <- normalization(data, sequence, qualityControls, input$normMethod)
      
      data[, sequence[, 1] %in% c("QC", "Sample")] <- normalizedData
      
      rv$tmpData <- data
      rv$tmpSequence <- sequence
      
      updateSelectInput(session, "selectpca1", selected = "Unsaved data", 
                        choices = c("Unsaved data", rv$choices))
      output$dttable <- renderDataTable(rv$tmpData, rownames = FALSE, options = 
                                          list(scrollX = TRUE, scrollY = "700px", pageLength = 20))
      sendSweetAlert(title = "Success", text = paste0("Data normalized using ", input$normMethod), type = "success")
    }
  })
  
  observeEvent(input$saveNormalization, {
    additionalInfo <- paste("Normalized with", input$normMethod, " method")
    updateDataAndSequence("Normalize first", input$newFileNorm, "_normalized", additionalInfo)
  })
  
  
  ## Transformation ##
  
  observeEvent(input$transform, {
    if (is.null(rv$activeFile)) {
      showNotification("No data", type = "error")
    } else if(input$logTransform == "None" & input$scaling == "None") {
      sendSweetAlert(session = session, title = "Warning", text = "No method selected.", type = "warning")
    } else {
      data <- rv$data[[rv$activeFile]]
      sequence <- rv$sequence[[rv$activeFile]]
      
      transformed <- transformation(data, sequence, input$logTransform, input$scaling)
      
      data[, sequence[, 1] %in% c("QC", "Sample")] <- transformed
      rv$tmpData <- data
      rv$tmpSequence <- sequence
      
      output$dttable <- renderDataTable(rv$tmpData, rownames = FALSE, options = list(scrollX = TRUE, scrollY = "700px", pageLength = 20))
      sendSweetAlert(session, title = "Success", text = "Data transformed.", type = "success")
    }
  })
  
  observeEvent(input$saveTransform, {
    additionalInfo <- paste(
      "Transformed with log transformation: ", input$logTransform,
      " and scaling: ", input$scaling
    )
    updateDataAndSequence("Transform first", input$newFileTransform, "_transformed", additionalInfo)
  })
  
  
  ## Statistical analysis ##
  
  observeEvent(input$testType, {
    sequence <- rv$sequence[[rv$activeFile]]
    enable("selectTest")
    switch(input$testType,
           GroupsUnpaired = {
             if(!any(complete.cases(sequence[, 4]))) {
               sendSweetAlert(session, "Oops!", "Invalid test. Provide information on different groups/conditions.", type = "error")
               disable("selectTest")
             }
           },
           GroupsPaired = {
             if(!any(complete.cases(sequence[, 4]))) {
               sendSweetAlert(session, "Oops!", "Invalid test. Provide information on different groups/conditions.", type = "error")
               disable("selectTest")
             }
             if(!any(complete.cases(sequence[, 6]))) {
               sendSweetAlert(session, "Oops!", "Invalid test. Indicate paired samples.", type = "error")
               disable("selectTest")
             }
           },
           GroupsTimeUnpaired = {
             if(!any(complete.cases(sequence[, 4]))) {
               sendSweetAlert(session, "Oops!", "Invalid test. Provide information on different groups/conditions.", type = "error")
               disable("selectTest")
             }
             if(!any(complete.cases(sequence[, 5]))) {
               sendSweetAlert(session, "Oops!", "Invalid test. Indicate time points.", type = "error")
               disable("selectTest")
             }
           },
           GroupsMultipleTime = {
             if(any(complete.cases(sequence[, 5])) & any(complete.cases(sequence[, 6]))) {
               sequence <- sequence[sequence[, 1] %in% "Sample" & complete.cases(sequence[, 4]), ]
               group_time <- getGroupTime(sequence)
               unique_values <- unique(group_time)
               combinations <- combn(unique_values, 2)
               valid_combinations <- combinations[, apply(combinations, 2, function(cols) is_valid_combination(cols[1], cols[2]))]
               contrasts <- generate_contrasts(as.matrix(valid_combinations)) # matrix bc if it's only 1 combination, valid_combinations is not a matrix and generate_contrasts fails
               updateCheckboxGroupInput(session, "contrasts", choices = contrasts, selected = NULL)
             } else {
               sendSweetAlert(session, "Oops!", "Invalid test. No paired samples or time points in dataset.", type = "error")
               disable("selectTest")
             }
           },
           CompareToReference = {
             if(!any(complete.cases(sequence[, 4]))) { #TODO or only one group
               sendSweetAlert(session, "Oops!", "Invalid test. Provide information on different groups/conditions.", type = "error")
               disable("selectTest")
             } else {
               updateSelectInput(session, "referenceGroup", label = NULL, choices = na.omit(sequence[, 'group']))
             }
           },
           {
             print('default')
           }
    )
  }, ignoreInit = TRUE
  )
  
  observeEvent(input$selectTest, {
    data <- rv$data[[rv$activeFile]]
    sequence <- rv$sequence[[rv$activeFile]]
    switch(input$testType, 
           GroupsUnpaired = {
             if(input$group1 == input$group2) {
               sendSweetAlert(session, "Oops!", "Choose different groups to compare.", type="error")
             } else {
               results <- groupComparison(data, sequence, c(input$group1, input$group2))
               rv$results[[rv$activeFile]][[length(rv$results[[rv$activeFile]])+1]] <- results
               names(rv$results[[rv$activeFile]])[length(rv$results[[rv$activeFile]])] <- paste0(input$group1, "_vs_", input$group2)
             }
           },
           GroupsPaired = {
             if(input$group1 == input$group2) {
               sendSweetAlert(session, "Oops!", "Choose different groups to compare.", type="error")
             } else {
               results <- groupComparisonPaired(data, sequence, c(input$group1, input$group2))
               rv$results[[rv$activeFile]][[length(rv$results[[rv$activeFile]])+1]] <- results
               names(rv$results[[rv$activeFile]])[length(rv$results[[rv$activeFile]])] <- paste0(input$group1, "_vs_", input$group2)
             }
           },
           GroupsTimeUnpaired = {
             groups <- c(input$group1_time, input$group2_time)
             times <- c(input$time1_time, input$time2_time)
             groupTime <- paste(groups, times, sep = "_")
             print(groupTime)
             results <- groupComparisonTime(data, sequence, groups, times)
             rv$results[[rv$activeFile]][[length(rv$results[[rv$activeFile]])+1]] <- results
             names(rv$results[[rv$activeFile]])[length(rv$results[[rv$activeFile]])] <- paste0(input$group1, "_vs_", input$group2)
           },
           GroupsMultipleTime = { # multi-level in limma 
             data <- data[sequence[, 1] %in% c("Name", "Sample")]
             sequence <- sequence[sequence[, 1] %in% c("Sample"), ]
             
             group_time <- getGroupTime(sequence)
             group_time <- factor(group_time, exclude = NA)
             paired <- factor(sequence[, 'paired'],  exclude = NA)
             results <- pairedAnalysis(data, group_time, input$contrasts, paired)
             
             rv$results[[rv$activeFile]] <- results
           },
           CompareToReference = {
             data <- data[sequence[, 1] %in% c("Name", "Sample")]
             groups <- sequence[complete.cases(sequence[, 4]), 4]
             results <- referenceGroupComparison(data, as.numeric(input$referenceGroup), groups)
             rv$results[[rv$activeFile]][[length(rv$results[[rv$activeFile]])+1]] <- results
           },
           {
             print('default')
           }
    )
    # Render one table for each contrast
    output$results_ui <- renderUI({
      lapply(seq_along(rv$results[[rv$activeFile]]), function(i) {
        fluidRow(
          column(12, strong(names(rv$results[[rv$activeFile]])[i])),
          column(12, box(width = NULL, DTOutput(paste0("results", i))))
        )
      })
    })
    lapply(seq_along(rv$results[[rv$activeFile]]), function(i) {
      output[[paste0("results", i)]] <- renderDT(
        rv$results[[rv$activeFile]][[i]], options = list(scrollX = TRUE),
      )
    })
  })
  
  
  ## Send data to PolySTest and VSClust ##
  
  observeEvent(input$export_polystest, {
    sequence <- rv$sequence[[rv$activeFile]]
    tdata <- rv$data[[rv$activeFile]][, sequence[, 1] %in% c("Name",  "Sample")]
    groups <- c(input$group1_polystest, input$group2_polystest)
    time <- c(input$time1_polystest, input$time2_polystest)
    selected <- selectPolySTest(tdata, sequence, groups, time)
    PolySTestMessage <- prepareMessage2(selected$selected, selected$selected_sequence, time)
    js$send_message(url="http://computproteomics.bmb.sdu.dk:443/app_direct/PolySTest/", 
                    dat=PolySTestMessage, tool="PolySTest")
  })
  
  observeEvent(input$send_polystest, {
    sequence <- rv$sequence[[rv$activeFile]]
    tdata <- rv$data[[rv$activeFile]][, sequence[, 1] %in% c("Name",  "Sample")]
    tseq <- sequence[sequence[, 1] %in% c("Name",  "Sample"), ]
    time <- complete.cases(tseq[, 5])
    if(any(complete.cases(tseq[, 5]))) {
      time <- unique(tseq[complete.cases(tseq[, 5]), 5])
    } else {
      time <- c("")
    }
    PolySTestMessage <- prepareMessage2(tdata, tseq, time)
    js$send_message(url="http://computproteomics.bmb.sdu.dk:443/app_direct/PolySTest/", 
                    dat=PolySTestMessage, tool="PolySTest")
  })
  
  observeEvent(input$send_vsclust, {
    sequence <- rv$sequence[[rv$activeFile]]
    tdata <- rv$data[[rv$activeFile]][, sequence[, 1] %in% c("Name",  "Sample")]
    tseq <- sequence[sequence[, 1] %in% c("Name",  "Sample"), ]
    VSClustMessage <- prepareMessage2(tdata, tseq)
    js$send_message(url="http://computproteomics.bmb.sdu.dk/app_direct/VSClust/",
                    dat=VSClustMessage, tool="VSClust")
  })
  
  
  
  
  
  #################
  # Lipid Heatmap #
  #################
  # Values is used for message display before and after data process
  values <- reactiveValues(
    runProcessClicked = FALSE,
    removed_data = NULL,
    grouped_data_frames = NULL,
    lipid_names = NULL,
    cleaning_stats = NULL  # <--- NEW: Stores the counts for the summary
  )
  
  
  # Create the inputs once; we will update their choices/selected later
  # Create the inputs once; we will update their choices/selected later
  output$select_group_ui_heatmap <- renderUI({
    req(isTRUE(values$runProcessClicked))   # <- hides UI until button is clicked
    
    column(
      width = 12,
      tagList(
        # CHANGED: Added multiple = TRUE to both inputs
        selectInput("selected_group_for_numerator",  "Select Group for numerator:",  choices = character(0), multiple = TRUE),
        selectInput("selected_group_for_denominator","Select Group for denominator:", choices = character(0), multiple = TRUE)
      )
    )
  })
  
  # Remember last chosen groups across reprocessing / dataset switches
  values$last_num <- NULL
  values$last_den <- NULL
  
  observeEvent(input$selected_group_for_numerator,  ignoreInit = TRUE, {
    values$last_num <- input$selected_group_for_numerator
  })
  observeEvent(input$selected_group_for_denominator, ignoreInit = TRUE, {
    values$last_den <- input$selected_group_for_denominator
  })
  
  
  
  
  
  
  # Renders the selector (hidden until a dataset is available)
  output$heatmap_name_col_ui <- renderUI({
    req(rv$activeFile, rv$data[[rv$activeFile]])
    this_data <- rv$data[[rv$activeFile]]
    cols <- colnames(this_data)
    
    
    # choose a default: prefer a name-ish column if present
    default_val <- if ("Compound_Name" %in% cols) {
      "Compound_Name"
    } else if ("Name" %in% cols) {
      "Name"
    } else if ("Original annotation" %in% cols) {
      "Original annotation"
    } else {
      cols[1]
    }
    
    tagList(
      br(),
      selectInput(
        "heatmap_name_col",
        "Select column with lipid names:",
        choices  = cols,
        selected = default_val,
        width = "100%"
      )
    )
  })
  
  # If  active dataset can change, keep the choices in sync:
  observeEvent(rv$activeFile, {
    req(rv$activeFile, rv$data[[rv$activeFile]])
    cols <- colnames(rv$data[[rv$activeFile]])
    
    # try to keep the previous selection if it still exists
    sel <- if (!is.null(input$heatmap_name_col) && input$heatmap_name_col %in% cols) {
      input$heatmap_name_col
    } else if ("Compound_Name" %in% cols) {
      "Compound_Name"
    } else if ("Name" %in% cols) {
      "Name"
    } else if ("Original annotation" %in% cols) {
      "Original annotation"
    } else {
      cols[1]
    }
    
    updateSelectInput(session, "heatmap_name_col", choices = cols, selected = sel)
  })
  
  
  # When button clicked in interface, all the following will be processed
  observeEvent(input$run_process, {
    
    
    # --- FIX START: Check if Sequence Exists ---
    # We check three things to be safe:
    # 1. Is there an active file selected? (rv$activeFile)
    # 2. Is the sequence list long enough to contain this file?
    # 3. Is the sequence data for this file actually there (not NULL)?
    
    has_sequence <- FALSE
    if (!is.null(rv$activeFile) && length(rv$sequence) >= rv$activeFile) {
      if (!is.null(rv$sequence[[rv$activeFile]])) {
        has_sequence <- TRUE
      }
    }
    
    if (!has_sequence) {
      # Option A: Use shinyalert (Prettier, requires useShinyalert() in UI)
      shinyalert::shinyalert(
        title = "Missing Sequence File",
        text = "Please upload a sequence file (metafile) before running data processing.",
        type = "warning"
      )
      
      
      
      return() # <--- CRITICAL: This stops the code here so it doesn't crash below!
    }
    # --- FIX END ---
    
    
    
    values$runProcessClicked <- TRUE
    
    sequence <- rv$sequence[[rv$activeFile]]
    data     <- rv$data[[rv$activeFile]]
    
    # --- STEP 1: Handle the User's Column Selection ---
    req(input$heatmap_name_col)
    name_col <- input$heatmap_name_col
    
    # Relocate and Rename
    if (name_col %in% colnames(data)) {
      data <- dplyr::relocate(data, dplyr::all_of(name_col), .before = 1)
    }
    colnames(data)[1] <- "Compound_Name"
    
    # 1. CAPTURE START COUNT
    n_start <- nrow(data)
    
    ###############
    # Data cleaning
    ###############
    
    # Apply formatting
    data[, 1] <- sapply(data[, 1], format_strings)
    
    # --- FIX: Normalize Lipid Class Case (pc -> PC) ---
    # This finds the text before the '(' and forces it to UPPERCASE.
    data[, 1] <- sub("^([^(]+)", "\\U\\1", data[, 1], perl = TRUE)
    
    data[, 1] <- sapply(data[, 1], make_total_name, only_if_multiple = FALSE)
    
    # 2. CAPTURE & REMOVE INVALID PATTERNS
    # Store the rows that WILL be removed (for the table)
    values$removed_data <- remove_patterned_rows(data) 
    n_invalid_format <- nrow(values$removed_data)
    
    # Filter rows (Keep only valid X(C:D) format)
    data <- filter_data_by_pattern(data)
    n_post_clean <- nrow(data)
    
    # Initialize info object
    merged_data_info <- NULL
    
    # --- STEP 2: Handle Dataset Selection (Original vs Merged) ---
    n_merged_loss <- 0 # Default to 0
    
    if (input$selected_dataset == "original") {
      data <- unique_compound_names(data)
    } else if (input$selected_dataset == "merged") {
      merged_data_info <- merged_info_function(data)
      
      # Identify sample columns
      sample_cols_indices <- which(sequence[, 'labels'] == "Sample")
      data <- data[, c(1, sample_cols_indices), drop = FALSE]
      sequence <- sequence[sequence[, 'labels'] %in% c("Name", "Sample"), ]
      
      # Run Merge
      n_before_merge <- nrow(data)
      data <- merge_duplicates(data)
      n_after_merge <- nrow(data)
      
      # Calculate how many rows were collapsed
      n_merged_loss <- n_before_merge - n_after_merge
    }
    
    # 3. CAPTURE FINAL COUNT
    n_final <- nrow(data)
    
    # SAVE STATS TO VALUES (So we can show them in the modal)
    values$cleaning_stats <- list(
      start = n_start,
      invalid = n_invalid_format,
      valid = n_post_clean,
      merged_loss = n_merged_loss,
      final = n_final
    )
    
    
    # The following is used in the tab: 'Lipid summary'.
    #grouped_samples <- process_lipid_data(sequence, data) # not used?
    output$groups_table <- renderTable({
      
      # Extract the 'Sample' labels and corresponding 'group' from 'sequence'
      sample_rows <- sequence[sequence$labels == "Sample", ]
      unique_groups <- unique(sample_rows$group)
      
      # Create the dataframe to be displayed as a table
      lipid_df_processed_data <- data.frame(
        Group = unique_groups,
        Samples = sapply(unique_groups, function(group) {
          sample_identifiers <- rownames(sample_rows)[sample_rows$group == group]
          paste(sample_identifiers, collapse = ", ")
        })
      )
      # Return the data frame to be rendered as a table
      lipid_df_processed_data
    })
    
    
    
    # Heatmap input selection  
    observeEvent(input$run_process, {
      processed_results <- process_lipid_data(sequence, data)
      values$grouped_data_frames <- create_grouped_data_frames(sequence, data)
      
      # --- FIX START: Stop if no matching data found ---
      if (is.null(values$grouped_data_frames) || length(values$grouped_data_frames) == 0) {
        shinyalert::shinyalert(
          title = "Data Mismatch",
          text = "Could not group data. Please check if you have uploade Sequences file, or if your Sequence file matches the column names in your Data file.",
          type = "error"
        )
        values$runProcessClicked <- FALSE # Reset the button state
        return() # Stop here to prevent the crash
      }
      # --- FIX END ---
      
      compound_names <- data[[1]]  # Extract the first column which contains compound names
      
      # Assuming that each grouped data frame has rows in the same order as "data"
      for (i in seq_along(values$grouped_data_frames)) {
        values$grouped_data_frames[[i]] <- cbind(Compound_Name = compound_names, values$grouped_data_frames[[i]])
      }
      
      # Extract unique group names from sequence
      unique_group_names <- unique(sequence[sequence$labels == "Sample", "group"])
      
      # Check if lengths of group names and grouped data frames match
      if (length(unique_group_names) == length(values$grouped_data_frames)) {
        # Apply the actual group names from the sequence file
        names(values$grouped_data_frames) <- unique_group_names
      } else {
        # If there's a mismatch, fallback to naming with numbers as before
        names(values$grouped_data_frames) <- paste("Group", seq_along(values$grouped_data_frames))
      }
      
      choices <- names(values$grouped_data_frames)
      
      # fallbacks if previous selection isn’t available in this dataset
      sel_num <- if (!is.null(values$last_num) && values$last_num %in% choices) {
        values$last_num
      } else {
        choices[1]
      }
      
      sel_den <- if (!is.null(values$last_den) && values$last_den %in% choices) {
        values$last_den
      } else {
        choices[ pmin(2, length(choices)) ]  # second choice if it exists, else first
      }
      
      updateSelectInput(session, "selected_group_for_numerator",
                        choices = choices, selected = sel_num)
      updateSelectInput(session, "selected_group_for_denominator",
                        choices = choices, selected = sel_den)
      
      
      
      
      
      
      # Create interactive table for selected numerator group. Displayed at the starting page of the 'Lipid Heatmap'
      # --- Helper function to combine columns from multiple selected groups ---
      get_combined_table_data <- function(selected_groups) {
        req(selected_groups, values$grouped_data_frames)
        
        # Filter to ensure groups exist in data
        valid_groups <- intersect(selected_groups, names(values$grouped_data_frames))
        if (length(valid_groups) == 0) return(NULL)
        
        # Start with the first group (includes Compound_Name)
        combined_df <- values$grouped_data_frames[[valid_groups[1]]]
        
        # If more than one group is selected, append their sample columns
        if (length(valid_groups) > 1) {
          for (grp in valid_groups[-1]) {
            # Get data for the next group
            next_df <- values$grouped_data_frames[[grp]]
            
            # Check if rows align (safety check)
            if (nrow(next_df) == nrow(combined_df)) {
              # cbind only the sample columns (exclude Compound_Name at col 1)
              combined_df <- cbind(combined_df, next_df[, -1, drop = FALSE])
            }
          }
        }
        return(combined_df)
      }
      
      # Create interactive table for selected numerator group
      output$numerator_group_table <- DT::renderDataTable({
        display_data <- get_combined_table_data(input$selected_group_for_numerator)
        req(display_data)
        
        DT::datatable(
          display_data,  
          options = list(scrollX = TRUE)  # Enable horizontal scrolling
        )
      })
      
      # Create interactive table for selected denominator group
      output$denominator_group_table <- DT::renderDataTable({
        display_data <- get_combined_table_data(input$selected_group_for_denominator)
        req(display_data)
        
        DT::datatable(
          display_data,  
          options = list(scrollX = TRUE)  
        )
      })
      
      
      output$select_lipid_ui <- renderUI({
        # Extract lipid classes from the first column of the current data
        values$lipid_names <- group_lipids_by_group(data)
        
        # Available choices
        choices <- c("All", sort(unique(values$lipid_names$group)))
        
        # Try to restore previous selection, but only keep items that still exist
        selected <- values$last_lipids
        if (!is.null(selected)) {
          selected <- intersect(selected, choices)
          # fallback if nothing intersects
          if (length(selected) == 0) selected <- "All"
        } else {
          selected <- "All"
        }
        
        selectizeInput(
          "selected_lipid", "Select lipid(s) to display:",
          choices  = choices,
          selected = selected,
          multiple = TRUE,
          options  = list(
            placeholder = 'Choose lipids...',
            plugins = list('remove_button')  # nice UX; optional
          )
        )
      })
      
      
      # Reactive expression to track the number of selected lipids or the "All" selection
      selected_lipid_count <- reactive({
        # If "All" is selected, we could set this to a value that causes the default text size to be used
        if ("All" %in% input$selected_lipid) {
          return(Inf)  # 'Inf' is used here as a flag for "All"
        } else {
          return(length(input$selected_lipid))
        }
      })
      
      
      
      reactiveP_value <- reactive({
        req(input$selected_group_for_numerator, input$selected_group_for_denominator)
        
        # --- Helper to pool data from multiple groups ---
        get_pooled_data <- function(selected_groups) {
          # filter to existing groups
          valid_groups <- intersect(selected_groups, names(values$grouped_data_frames))
          if (length(valid_groups) == 0) return(NULL)
          
          # Start with the first group's dataframe
          pooled <- values$grouped_data_frames[[valid_groups[1]]]
          
          # If multiple groups selected, cbind the sample columns (skipping Compound_Name)
          if (length(valid_groups) > 1) {
            for (g in valid_groups[-1]) {
              # cbind columns 2..N (samples)
              pooled <- cbind(pooled, values$grouped_data_frames[[g]][, -1, drop = FALSE])
            }
          }
          return(pooled)
        }
        
        numerator_data <- get_pooled_data(input$selected_group_for_numerator)
        denominator_data <- get_pooled_data(input$selected_group_for_denominator)
        
        # Ensure there is data to work with
        if (is.null(numerator_data) || is.null(denominator_data) || 
            nrow(numerator_data) == 0 || nrow(denominator_data) == 0) {
          return(NULL)
        }
        
        # Initialize a vector to store the p-values
        p_values <- numeric(nrow(numerator_data))
        
        # Loop through each row to perform the t-test
        for (i in 1:nrow(numerator_data)) {
          # Extract the numerical values for numerator and denominator, excluding the first column
          # as.numeric ensures we get a vector, even if multiple groups are pooled
          num_values <- as.numeric(numerator_data[i, -1])
          denom_values <- as.numeric(denominator_data[i, -1])
          
          # Check if data is constant or contains NA values
          if (length(unique(num_values)) == 1 || length(unique(denom_values)) == 1 ||
              any(is.na(num_values)) || any(is.na(denom_values))) {
            p_values[i] <- NA  # Assign NA or another appropriate value
          } else {
            # Perform the t-test
            try({
              t_test_result <- t.test(num_values, denom_values)
              p_values[i] <- t_test_result$p.value
            }, silent = TRUE)
          }
        }
        
        # Apply Benjamini-Hochberg correction to p-values
        adjusted_p_values <- p.adjust(p_values, method = "BH")
        
        # Create a new data frame with 'Compound_Name', 'p_value', and 'padj'
        p_value_data <- data.frame(
          Compound_Name = numerator_data$Compound_Name,  
          p_value = p_values,
          padj = adjusted_p_values
        )
        
        # Filter p-values on adjusted_p_values based on ui input
        p_value_data <- p_value_data[!is.na(p_value_data$padj) & p_value_data$padj < input$p_value_adj, ]
        return(p_value_data)
      })
      
      
      # Reactive expression to calculate logFC
      reactiveLogFC <- reactive({
        # The required data input for the data handling. 
        req(input$selected_group_for_numerator, input$selected_group_for_denominator)
        
        # --- Helper to pool data (Same logic as above) ---
        get_pooled_data <- function(selected_groups) {
          valid_groups <- intersect(selected_groups, names(values$grouped_data_frames))
          if (length(valid_groups) == 0) return(NULL)
          pooled <- values$grouped_data_frames[[valid_groups[1]]]
          if (length(valid_groups) > 1) {
            for (g in valid_groups[-1]) {
              pooled <- cbind(pooled, values$grouped_data_frames[[g]][, -1, drop = FALSE])
            }
          }
          return(pooled)
        }
        
        # Define data input
        numerator_data <- get_pooled_data(input$selected_group_for_numerator)
        denominator_data <- get_pooled_data(input$selected_group_for_denominator)
        
        req(numerator_data, denominator_data)
        
        # Removes the first column (Names) of the data, as it is not needed for the calculation.
        numerator_vals <- numerator_data[, -1, drop = FALSE]
        denominator_vals <- denominator_data[, -1, drop = FALSE]
        
        # Calculate means across ALL pooled samples
        numerator_data_means <- rowMeans(numerator_vals, na.rm = TRUE) 
        denominator_data_means <- rowMeans(denominator_vals, na.rm = TRUE) 
        numerator_data_means <- data.frame(numerator_data_means)
        denominator_data_means <- data.frame(denominator_data_means)
        
        # Extract the compound names
        compound_names <- numerator_data[[1]]
        
        # Calculate logFC
        logFC_data <- log2((numerator_data_means + 1e-6) / (denominator_data_means + 1e-6))
        # Rename a single column
        colnames(logFC_data)[colnames(logFC_data) == "numerator_data_means"] <- "logFC"
        
        logFC <- data.frame(Compound_Name = compound_names, logFC = logFC_data)
        
        # Continue filtering based on lipid selection
        if (!"All" %in% input$selected_lipid) {
          logFC <- logFC[values$lipid_names$group %in% input$selected_lipid, ]
        }
        
        filtered_data <- logFC
        return(filtered_data) # Used for Heatmap display 
      })
      
      
      
      ##### Render UI for different thresholds within the app. 
      
      # Render UI for maximum p-value input
      output$p_value_max_ui <- renderUI({
        numericInput("p_value_max", 
                     "Maximum p-value:", 
                     value = 1, 
                     min = 0, 
                     step = 0.01)
      })
      
      # Render UI for maximum p-value input
      output$p_value_adj <- renderUI({
        numericInput("p_value_adj", 
                     "Maximum p-value_adj:", 
                     value = 1, 
                     min = 0, 
                     step = 0.01)
      })
      
      # Render UI for logFC input
      output$logFC_input_ui <- renderUI({
        tagList(
          numericInput("logFC_input", 
                       "Enter logFC threshold:", 
                       value = 0,
                       min = 0)
        )
      })
      
      # Add this in the UI section where other inputs are rendered
      output$min_lipids_per_class_ui <- renderUI({
        numericInput("min_lipids_per_class", 
                     "Minimum number of lipids per class:", 
                     value = 2, 
                     min = 1, 
                     step = 1)
      })
      
      
      
      #### Filtration within the app
      
      # Reactive expression to filter data based on p-value and logFC thresholds,
      # plus the amount of lipids within their class.
      #### Filtration within the app
      
      # Reactive expression to filter data based on:
      # - p-value threshold
      # - logFC threshold
      # - Carbon chain range
      # - Double bonds range
      # - minimum lipids per FacetClass
      reactiveFilteredData <- reactive({
        logFC_data   <- reactiveLogFC()
        p_value_data <- reactiveP_value()
        
        # Join on Compound_Name (padj filtering already applied inside reactiveP_value)
        filtered_data <- dplyr::inner_join(logFC_data, p_value_data, by = "Compound_Name")
        
        # Basic thresholds: p-value & logFC
        filtered_data <- filtered_data %>%
          dplyr::filter(!is.na(.data$p_value) & .data$p_value <= input$p_value_max) %>%
          dplyr::filter(!is.na(.data$logFC)   & abs(.data$logFC) >= input$logFC_input)
        
        # If nothing left -> return early
        if (nrow(filtered_data) == 0) {
          return(filtered_data)
        }
        
        # ---- Name mapping: Class / Carbon / Double / FacetClass ----
        nm <- compute_names_mapping(filtered_data$Compound_Name)
        
        # If mapping failed for some reason, just return what we have
        if (nrow(nm) == 0) {
          return(filtered_data[0, , drop = FALSE])
        }
        
        # FacetClass: e.g. "TG_1(58:8)" -> "TG_1"
        nm$FacetClass <- sub("\\s*\\(.*$", "", nm$Compound_Name)
        
        # make Carbon / Double numeric for filtering
        nm$Carbon <- suppressWarnings(as.integer(nm$Carbon))
        nm$Double <- suppressWarnings(as.integer(nm$Double))
        
        # ---- Carbon chain range filter (if slider exists) ----
        if (!is.null(input$carbon_range) && length(input$carbon_range) == 2) {
          nm <- nm[
            !is.na(nm$Carbon) &
              nm$Carbon >= input$carbon_range[1] &
              nm$Carbon <= input$carbon_range[2],
            ,
            drop = FALSE
          ]
        }
        
        # ---- Double bonds range filter (if slider exists) ----
        if (!is.null(input$double_range) && length(input$double_range) == 2) {
          nm <- nm[
            !is.na(nm$Double) &
              nm$Double >= input$double_range[1] &
              nm$Double <= input$double_range[2],
            ,
            drop = FALSE
          ]
        }
        
        # If all lipids were removed by Carbon/Double filtering
        if (nrow(nm) == 0) {
          return(filtered_data[0, , drop = FALSE])
        }
        
        # ---- Facet-wise min lipids per class (using FacetClass from nm) ----
        facet_counts_df <- nm %>%
          dplyr::filter(!is.na(.data$FacetClass)) %>%
          dplyr::count(.data$FacetClass, name = "Count")
        
        facets_to_keep <- facet_counts_df$FacetClass[
          facet_counts_df$Count >= input$min_lipids_per_class
        ]
        
        # Keep only compounds in FacetClasses that meet the threshold
        nm <- nm[
          !is.na(nm$FacetClass) & nm$FacetClass %in% facets_to_keep,
          ,
          drop = FALSE
        ]
        
        if (nrow(nm) == 0) {
          return(filtered_data[0, , drop = FALSE])
        }
        
        # ---- Finally, restrict filtered_data to the surviving Compound_Names ----
        filtered_data <- filtered_data[
          filtered_data$Compound_Name %in% nm$Compound_Name,
          ,
          drop = FALSE
        ]
        
        filtered_data
      })
      
      
      # p-values for ALL lipids (no filtering); used only for drawing outlines
      # p-values for ALL lipids (no filtering); used only for drawing outlines
      reactiveP_value_all <- reactive({
        req(input$selected_group_for_numerator, input$selected_group_for_denominator)
        
        # --- Helper to pool data ---
        get_pooled_data <- function(selected_groups) {
          valid_groups <- intersect(selected_groups, names(values$grouped_data_frames))
          if (length(valid_groups) == 0) return(NULL)
          pooled <- values$grouped_data_frames[[valid_groups[1]]]
          if (length(valid_groups) > 1) {
            for (g in valid_groups[-1]) {
              pooled <- cbind(pooled, values$grouped_data_frames[[g]][, -1, drop = FALSE])
            }
          }
          return(pooled)
        }
        
        numerator_data   <- get_pooled_data(input$selected_group_for_numerator)
        denominator_data <- get_pooled_data(input$selected_group_for_denominator)
        
        if (is.null(numerator_data) || is.null(denominator_data) ||
            nrow(numerator_data) == 0 || nrow(denominator_data) == 0) return(NULL)
        
        p_values <- numeric(nrow(numerator_data))
        
        for (i in 1:nrow(numerator_data)) {
          num_values   <- as.numeric(numerator_data[i, -1])
          denom_values <- as.numeric(denominator_data[i, -1])
          
          if (length(unique(num_values)) == 1 || length(unique(denom_values)) == 1 ||
              any(is.na(num_values)) || any(is.na(denom_values))) {
            p_values[i] <- NA
          } else {
            try({
              p_values[i] <- t.test(num_values, denom_values)$p.value
            }, silent = TRUE)
          }
        }
        
        data.frame(
          Compound_Name = numerator_data$Compound_Name,
          p_value = p_values,
          padj    = p.adjust(p_values, method = "BH"),
          row.names = NULL
        )
      })    
      # UI for Carbon chain range
      output$carbon_range_ui <- renderUI({
        # Use all cleaned lipid names in this processed dataset
        nm_all <- compute_names_mapping(data[[1]])
        
        carbon_vals <- suppressWarnings(as.integer(nm_all$Carbon))
        carbon_vals <- carbon_vals[is.finite(carbon_vals)]
        if (length(carbon_vals) == 0) return(NULL)
        
        sliderInput(
          "carbon_range",
          "Carbon chain range:",
          min   = min(carbon_vals),
          max   = max(carbon_vals),
          value = c(min(carbon_vals), max(carbon_vals)),
          step  = 1
        )
      })
      
      # UI for Double-bond range
      output$double_range_ui <- renderUI({
        nm_all <- compute_names_mapping(data[[1]])
        
        double_vals <- suppressWarnings(as.integer(nm_all$Double))
        double_vals <- double_vals[is.finite(double_vals)]
        if (length(double_vals) == 0) return(NULL)
        
        sliderInput(
          "double_range",
          "Double bonds range:",
          min   = min(double_vals),
          max   = max(double_vals),
          value = c(min(double_vals), max(double_vals)),
          step  = 1
        )
      })
      
      
      
      
      
      # p-values for ALL lipids (no filtering); used only for drawing outlines
      reactiveP_value_all <- reactive({
        req(input$selected_group_for_numerator, input$selected_group_for_denominator)
        
        numerator_data   <- grouped_data_frames[[input$selected_group_for_numerator]]
        denominator_data <- grouped_data_frames[[input$selected_group_for_denominator]]
        
        if (nrow(numerator_data) == 0 || nrow(denominator_data) == 0) return(NULL)
        
        p_values <- numeric(nrow(numerator_data))
        
        for (i in 1:nrow(numerator_data)) {
          num_values   <- numerator_data[i, -1]
          denom_values <- denominator_data[i, -1]
          
          if (length(unique(num_values)) == 1 || length(unique(denom_values)) == 1 ||
              any(is.na(num_values)) || any(is.na(denom_values))) {
            p_values[i] <- NA
          } else {
            p_values[i] <- t.test(num_values, denom_values)$p.value
          }
        }
        
        data.frame(
          Compound_Name = numerator_data$Compound_Name,
          p_value = p_values,
          padj    = p.adjust(p_values, method = "BH"),
          row.names = NULL
        )
      })
      
      
      
      # Warring message if no data meets the threshold, but does not show if 'all' lipids are selected.
      output$filteredDataWarning <- renderUI({
        filtered_data <- reactiveFilteredData()
        
        if (selected_lipid_count() == 0) {
          # No lipids selected, do not show any message
          return(NULL)
        } else if (nrow(filtered_data) == 0 && selected_lipid_count() >= 1) {
          # No data meets the filtering criteria and lipids are selected
          div(
            style = "color: red; font-weight: bold;",
            "Warning: No data meets the filtering criteria."
          )
        } else {
          # Data exists or no lipids are selected, no warning needed
          NULL
        }
      })
      
      
      # Build overlay dataset with tile positions for significant lipids
      sig_points <- reactive({
        if (!isTRUE(input$outline_sig)) return(NULL)
        
        base_df <- reactiveFilteredData()       # the lipids currently shown in heatmap
        pv_all  <- reactiveP_value_all()
        if (is.null(base_df) || nrow(base_df) == 0 || is.null(pv_all)) return(NULL)
        
        # join to get both p_value and padj for the lipids actually plotted
        j <- merge(base_df["Compound_Name"], pv_all, by = "Compound_Name", all.x = TRUE)
        
        metric <- if (identical(input$sig_metric, "padj")) "padj" else "p_value"
        j <- j[!is.na(j[[metric]]) & j[[metric]] <= input$sig_threshold, , drop = FALSE]
        if (nrow(j) == 0) return(NULL)
        
        nm  <- map_lipid_names(x = j$Compound_Name)  # gives Class
        pos <- summarize_cd(j$Compound_Name)         # gives totalC, totalD
        
        df <- data.frame(
          Compound_Name = j$Compound_Name,
          Class  = nm$Class,
          totalC = pos[, "totalC"],
          totalD = pos[, "totalD"],
          stringsAsFactors = FALSE
        )
        
        df <- df[!is.na(df$totalC) & !is.na(df$totalD), , drop = FALSE]
        if (nrow(df) == 0) return(NULL)
        df
      })
      
      
      
      
      ###### Creating the lipid heatmap plot
      heatmap_plot_data <- reactive({
        filtered_data <- reactiveFilteredData()
        req(nrow(filtered_data) > 0)
        
        num_group <- input$selected_group_for_numerator
        den_group <- input$selected_group_for_denominator
        
        ## --- MAIN TITLE ---------------------------------------------------------
        main_title <- if (!is.null(input$main_title) && nzchar(input$main_title)) {
          input$main_title
        } else {
          NULL
        }
        
        ## --- SUBTITLE: user text + custom group joiner -------------------------
        user_txt <- if (!is.null(input$sub_title)) trimws(input$sub_title) else ""
        join_txt <- if (!is.null(input$group_join)) trimws(input$group_join) else ""
        if (!nzchar(join_txt)) join_txt <- "vs"
        
        group_label <- if (!is.null(num_group) && nzchar(num_group) &&
                           !is.null(den_group) && nzchar(den_group)) {
          paste(num_group, join_txt, den_group)
        } else {
          ""
        }
        
        if (isTRUE(input$auto_subtitle_groups)) {
          if (nzchar(user_txt) && nzchar(group_label)) {
            subtitle_text <- paste(user_txt, group_label)
          } else if (!nzchar(user_txt) && nzchar(group_label)) {
            subtitle_text <- group_label
          } else if (nzchar(user_txt) && !nzchar(group_label)) {
            subtitle_text <- user_txt
          } else {
            subtitle_text <- NULL
          }
        } else {
          subtitle_text <- if (nzchar(user_txt)) user_txt else NULL
        }
        
        ## --- NAME MAPPING -------------------------------------------------------
        nm <- compute_names_mapping(filtered_data$Compound_Name)
        
        plot_df <- dplyr::left_join(
          filtered_data,
          nm[, c("Compound_Name", "Class", "Carbon", "Double")],
          by = "Compound_Name"
        )
        plot_df$Class  <- nm$Class[match(plot_df$Compound_Name, nm$Compound_Name)]
        plot_df$Carbon <- as.integer(plot_df$Carbon)
        plot_df$Double <- as.integer(plot_df$Double)
        
        # Facet variable (handles isoforms: TG_1(58:8) -> TG_1)
        plot_df$FacetClass <- sub("\\s*\\(.*$", "", plot_df$Compound_Name)
        plot_df$FacetClass <- droplevels(factor(plot_df$FacetClass))
        
        ## --- facet-wise padding to avoid tight axes -----------------------------
        min_span_x <- 3
        min_span_y <- 3
        
        pad_tbl <- plot_df %>%
          dplyr::group_by(FacetClass) %>%
          dplyr::summarise(
            xmin = min(Carbon, na.rm = TRUE),
            xmax = max(Carbon, na.rm = TRUE),
            ymin = min(Double, na.rm = TRUE),
            ymax = max(Double, na.rm = TRUE),
            .groups = "drop"
          ) %>%
          dplyr::mutate(
            xmin = floor(xmin - 0.5), xmax = ceiling(xmax + 0.5),
            ymin = floor(ymin - 0.5), ymax = ceiling(ymax + 0.5),
            span_x = pmax(xmax - xmin, min_span_x),
            span_y = pmax(ymax - ymin, min_span_y),
            cx = (xmin + xmax) / 2, cy = (ymin + ymax) / 2,
            xmin = floor(cx - span_x / 2), xmax = ceiling(cx + span_x / 2),
            ymin = floor(cy - span_y / 2), ymax = ceiling(cy + span_y / 2)
          )
        
        pad_df <- rbind(
          data.frame(FacetClass = pad_tbl$FacetClass,
                     Carbon = pad_tbl$xmin, Double = pad_tbl$ymin),
          data.frame(FacetClass = pad_tbl$FacetClass,
                     Carbon = pad_tbl$xmax, Double = pad_tbl$ymax)
        )
        
        ## --- facet layout -------------------------------------------------------
        ## --- DYNAMIC CALCULATION ------------------------------------------------
        # 1. Count how many unique facets (lipid classes) we have
        n_facets <- length(unique(plot_df$FacetClass))
        
        # 2. Determine Columns
        # If Manual: use input. If Auto: default to 3.
        if (input$layout_mode == "custom" && !is.null(input$facet_cols)) {
          ncol_facets <- as.integer(input$facet_cols)
        } else {
          ncol_facets <- 3L
        }
        
        # 3. Calculate necessary Rows
        nrow_facets <- ceiling(n_facets / ncol_facets)
        
        ## --- WIDTH/HEIGHT LOGIC -------------------------------------------------
        if (input$layout_mode == "auto") {
          # --- AUTO MODE ---
          # Calculate dynamic height: 
          # Assign ~300px per row of charts + 150px buffer for titles/legends
          # Assign ~350px per column + buffer
          
          calc_height <- (nrow_facets * 300) + 150
          calc_width  <- (ncol_facets * 350) + 100
          
          # Set limits so it doesn't get too small or insanely large automatically
          plot_height_px <- max(600, min(12000, calc_height))
          plot_width_px  <- max(1000, min(5000, calc_width))
          
        } else {
          # --- CUSTOM MODE ---
          # Use user inputs, with fallbacks
          plot_height_px <- if (!is.null(input$plot_height_px) && 
                                !is.na(input$plot_height_px) && 
                                input$plot_height_px > 0) {
            input$plot_height_px
          } else {
            1000
          }
          
          plot_width_px <- if (!is.null(input$plot_width_px) && 
                               !is.null(input$plot_width_px) && 
                               input$plot_width_px > 0) {
            input$plot_width_px
          } else {
            1100
          }
        }
        
        # clamp (keep existing safety limits)
        min_h <- 400; max_h <- 15000 # Increased max_h slightly for big datasets
        min_w <- 400; max_w <- 6000
        plot_height_px <- max(min_h, min(max_h, plot_height_px))
        plot_width_px <- max(min_w, min(max_w, plot_width_px))
        
        ## --- Color limits / clamping --------------------------------------------
        logFC_range <- range(plot_df$logFC, na.rm = TRUE)
        if (input$selected_logfc_sclae_bar == "Manual") {
          lim <- input$logFC_scale_manual
          fill.limits <- c(-lim, lim)
        } else {
          fill.limits <- c(min(logFC_range), max(logFC_range))
        }
        
        plot_df$fill_clamped <- pmax(pmin(plot_df$logFC, fill.limits[2]), fill.limits[1])
        
        # 1. Out-of-bounds logFC annotation
        plot_df$extreme_label <- ifelse(
          plot_df$logFC > fill.limits[2], "+",
          ifelse(plot_df$logFC < fill.limits[1], "-", "")
        )
        
        # 2. Merged isoform annotation (Check if lipid is in merged_data_info)
        if (!is.null(merged_data_info) && "Compound_Name" %in% colnames(merged_data_info)) {
          plot_df$is_merged <- plot_df$Compound_Name %in% merged_data_info$Compound_Name
        } else {
          plot_df$is_merged <- FALSE
        }
        
        # 3. Combine annotations to prevent overlapping text on the plot
        # Output example: "+" (out of bounds), "•" (merged), or "+•" (both)
        plot_df$cell_label <- paste0(
          plot_df$extreme_label,
          ifelse(plot_df$is_merged, "•", "")
        )
        
        ## --- tick helper --------------------------------------------------------
        int_breaks <- function(n = 6) {
          function(lims) {
            rng <- lims[2] - lims[1]
            if (!is.finite(rng)) return(lims)
            step <- max(1, ceiling(rng / n))
            seq(floor(lims[1]), ceiling(lims[2]), by = step)
          }
        }
        
        ## --- significance overlay -----------------------------------------------
        sig_df <- NULL
        if (isTRUE(input$outline_sig)) {
          metric_col <- if (identical(input$sig_metric, "padj")) "padj" else "p_value"
          cutoff <- input$sig_threshold
          if (is.null(cutoff) || is.na(cutoff)) cutoff <- 0.05
          cutoff <- max(0, min(1, as.numeric(cutoff)))
          
          if (metric_col %in% names(plot_df)) {
            sig_df <- dplyr::filter(
              plot_df,
              !is.na(.data[[metric_col]]) & .data[[metric_col]] <= cutoff
            )
            if (nrow(sig_df) == 0) sig_df <- NULL
          }
          
          if (!is.null(sig_df) && identical(input$sig_shape, "circle")) {
            mval <- pmax(sig_df[[metric_col]], .Machine$double.xmin)
            sig_df$size_raw <- -log10(mval)
            min_mm <- 2.5; max_mm <- 9
            rng <- range(sig_df$size_raw[is.finite(sig_df$size_raw)], na.rm = TRUE)
            sig_df$size_bubble <- if (is.finite(rng[1]) && is.finite(rng[2]) && diff(rng) > 0) {
              min_mm + (sig_df$size_raw - rng[1]) * (max_mm - min_mm) / diff(rng)
            } else {
              (min_mm + max_mm) / 2
            }
          }
        }
        
        ## --- tile border settings (already installed) ---------------------------
        border_color <- if (isTRUE(input$tile_border_show) &&
                            !is.null(input$tile_border_color) &&
                            !is.na(input$tile_border_size) &&
                            input$tile_border_size > 0) {
          input$tile_border_color
        } else {
          NA
        }
        
        border_size <- if (isTRUE(input$tile_border_show) &&
                           !is.na(input$tile_border_size) &&
                           input$tile_border_size > 0) {
          input$tile_border_size
        } else {
          0
        }
        
        ## --- LEGEND SIDE + TITLE ALIGNMENT (NEW) --------------------------------
        legend_side <- if (!is.null(input$legend_side)) tolower(input$legend_side) else "top"
        if (legend_side %in% c("none", "hide")) {
          legend_pos_value <- "none"
        } else if (legend_side %in% c("top", "bottom", "left", "right")) {
          legend_pos_value <- legend_side
        } else {
          legend_pos_value <- "top"
        }
        
        colorbar_direction <- if (legend_pos_value %in% c("left", "right")) "vertical" else "horizontal"
        label_position     <- if (colorbar_direction == "horizontal") "bottom" else "right"
        
        title_hjust    <- if (!is.null(input$title_hjust))    input$title_hjust    else 0.5
        subtitle_hjust <- if (!is.null(input$subtitle_hjust)) input$subtitle_hjust else 0.5
        
        # NEW: base font family for all text
        base_family <- if (!is.null(input$font_family) &&
                           nzchar(input$font_family) &&
                           input$font_family != "Default") {
          input$font_family
        } else {
          NULL  # use ggplot2 / R default
        }
        
        
        # --- Compute bar dimensions depending on orientation ---------------------
        bw <- input$barwidth
        bh <- input$barheight
        
        if (colorbar_direction == "vertical") {
          # When the bar is vertical (legend on left/right), flip width/height
          tmp <- bw
          bw  <- bh
          bh  <- tmp
        }
        
        ## --- base plot -----------------------------------------------------------
        p <- ggplot2::ggplot(plot_df, ggplot2::aes(Carbon, Double)) +
          ggplot2::geom_blank(data = pad_df,
                              ggplot2::aes(x = Carbon, y = Double)) +
          ggplot2::geom_tile(
            ggplot2::aes(fill = fill_clamped),
            width  = 0.95,
            height = 0.95,
            color  = border_color,
            linewidth = border_size
          ) +
          ggplot2::geom_text(ggplot2::aes(label = cell_label), size = 5, color = "black", na.rm = TRUE) +
          ggplot2::scale_x_continuous(
            breaks = int_breaks(6),
            expand = ggplot2::expansion(mult = c(0.01, 0.01))
          ) +
          ggplot2::scale_y_continuous(
            breaks = int_breaks(6),
            expand = ggplot2::expansion(mult = c(0.01, 0.01))
          ) +
          ggplot2::scale_fill_gradient2(
            low    = input$low_color,
            mid    = input$mid_color,
            high   = input$high_color,
            limits = fill.limits,
            space  = "Lab",
            name   = expression(log[2](FC)),
            guide  = if (identical(legend_pos_value, "none")) "none" else
              ggplot2::guide_colorbar(
                direction      = colorbar_direction,  # horizontal vs vertical
                title.position = "top",
                title.hjust    = 0.5,
                label.position = label_position,
                barwidth       = bw,
                barheight      = bh
              )
          ) +
          ggplot2::facet_wrap(
            ~ FacetClass,
            scales = "free",
            ncol   = ncol_facets,
            drop   = TRUE
          ) +
          ggplot2::theme(
            # Base font for all text
            text = ggplot2::element_text(family = base_family),
            
            panel.background = ggplot2::element_rect(
              fill = input$panel_bg_color, color = "white"
            ),
            strip.background = ggplot2::element_rect(
              fill = input$strip_bg_color, color = "white"
            ),
            strip.text = ggplot2::element_text(
              color = input$strip_text_color,
              face  = "bold",
              size  = input$strip_text_size
            ),
            axis.text.x = ggplot2::element_text(
              angle = input$axis_text_x_angle,
              size  = input$axis_text_x_size
            ),
            axis.text.y  = ggplot2::element_text(size = input$axis_text_y_size),
            axis.title   = ggplot2::element_text(size = input$axis_title_size),
            legend.title = ggplot2::element_text(size = input$legend_title_size),
            legend.text  = ggplot2::element_text(size = input$legend_text_size),
            axis.title.x = ggplot2::element_text(size = input$axis_title_x_size),
            axis.title.y = ggplot2::element_text(size = input$axis_title_y_size),
            plot.title   = ggplot2::element_text(
              size  = input$plot_title_size,
              face  = "bold",
              hjust = title_hjust
            ),
            plot.subtitle = ggplot2::element_text(
              size  = input$plot_subtitle_size,
              face  = if (isTRUE(input$plot_subtitle_bold)) "bold" else "plain",
              hjust = subtitle_hjust
            ),
            
            # --- NEW: spacing & margins in mm ---
            panel.spacing = grid::unit(
              if (!is.null(input$panel_spacing_mm)) input$panel_spacing_mm else 2,
              "mm"
            ),
            plot.margin = ggplot2::margin(
              t = if (!is.null(input$margin_top_mm))    input$margin_top_mm    else 5,
              r = if (!is.null(input$margin_right_mm))  input$margin_right_mm  else 5,
              b = if (!is.null(input$margin_bottom_mm)) input$margin_bottom_mm else 5,
              l = if (!is.null(input$margin_left_mm))   input$margin_left_mm   else 5,
              unit = "mm"
            ),
            
            
            legend.position = legend_pos_value
          ) +
          
          ggplot2::labs(
            x        = input$x_axis_label,
            y        = input$y_axis_label,
            title    = main_title,
            subtitle = subtitle_text
          )
        
        ## --- significance overlays ----------------------------------------------
        if (!is.null(sig_df)) {
          if (identical(input$sig_shape, "circle")) {
            p <- p +
              ggplot2::geom_point(
                data = sig_df,
                ggplot2::aes(x = Carbon, y = Double, size = size_bubble),
                shape  = 21,
                fill   = NA,
                colour = if (!is.null(input$sig_outline_color)) input$sig_outline_color else "navy",
                stroke = if (!is.null(input$sig_outline_size)) input$sig_outline_size else 0.7,
                show.legend = FALSE
              ) +
              ggplot2::scale_size_identity()
          } else {
            p <- p +
              ggplot2::geom_tile(
                data = sig_df,
                ggplot2::aes(x = Carbon, y = Double),
                fill      = NA,
                color     = if (!is.null(input$sig_outline_color)) input$sig_outline_color else "navy",
                linewidth = if (!is.null(input$sig_outline_size)) input$sig_outline_size else 0.7,
                width     = 0.95,
                height    = 0.95,
                show.legend = FALSE
              )
          }
        }
        
        ## --- grid on/off --------------------------------------------------------
        if (!isTRUE(input$show_grid)) {
          # No grid lines at all
          p <- p + ggplot2::theme(
            panel.grid.major = ggplot2::element_blank(),
            panel.grid.minor = ggplot2::element_blank()
          )
        } else {
          # Show major grid lines in user-selected color, no minor grid
          p <- p + ggplot2::theme(
            panel.grid.major = ggplot2::element_line(
              color = input$grid_color,
              linewidth = 0.3
            ),
            panel.grid.minor = ggplot2::element_blank()
          )
        }
        
        
        list(plot = p, height = plot_height_px, width = plot_width_px)
      })
      
      
      
      
      
      
      # Render the heatmap plot with dynamic width and height (in px)
      output$heatmapPlot <- renderPlot({
        heatmap_plot_data()$plot
      },
      height = function() {
        heatmap_plot_data()$height
      },
      width = function() {
        heatmap_plot_data()$width
      })
      
      
      
      
      
      # Layout for visualization (uses the same dynamic height; width on the plot itself)
      output$visualization_ui <- renderUI({
        plot_info <- heatmap_plot_data()
        plot_h <- plot_info$height  # px
        plot_w <- plot_info$width   # px
        
        if (input$split_screen) {
          # Heatmap + table side by side, same vertical space
          fluidRow(
            column(
              width = 6,
              div(
                style = paste0("width: 100%; height: ", plot_h, "px; overflow-y: auto;"),
                withSpinner(
                  plotOutput(
                    "heatmapPlot",
                    width  = paste0(plot_w, "px"),
                    height = paste0(plot_h, "px")
                  )
                )
              )
            ),
            column(
              width = 6,
              div(
                style = paste0("width: 100%; height: ", plot_h, "px; overflow-y: auto;"),
                withSpinner(dataTableOutput("pValueTable_2"))
              )
            )
          )
        } else {
          # Only heatmap
          div(
            style = paste0("width: 100%; height: ", plot_h, "px; overflow-y: auto;"),
            withSpinner(
              plotOutput(
                "heatmapPlot",
                width  = paste0(plot_w, "px"),
                height = paste0(plot_h, "px"),
                click = "heatmap_click"
              )
            )
          )
        }
      })
      
      
      
      
      # ---- Color palette presets (CB-friendly) -------------------------------
      observeEvent(input$palette_preset, {
        pal <- input$palette_preset
        if (is.null(pal) || pal == "manual") return()
        
        # Each branch overwrites low / mid / high logFC colors
        if (pal == "default") {
          # Your current default
          updateColourInput(session, "low_color",  value = "#4575b4")
          updateColourInput(session, "mid_color",  value = "#FFFFFF")
          updateColourInput(session, "high_color", value = "#d73027")
          
        } else if (pal == "blue_orange") {
          # Okabe–Ito blue vs vermillion (color-blind friendly)
          updateColourInput(session, "low_color",  value = "#0072B2")  # blue
          updateColourInput(session, "mid_color",  value = "#FFFFFF")
          updateColourInput(session, "high_color", value = "#D55E00")  # vermillion
          
        } else if (pal == "purple_green") {
          # Okabe–Ito purple vs green (color-blind friendly)
          updateColourInput(session, "low_color",  value = "#CC79A7")  # purple
          updateColourInput(session, "mid_color",  value = "#FFFFFF")
          updateColourInput(session, "high_color", value = "#009E73")  # green
          
        } else if (pal == "viridis_like") {
          # Viridis-inspired sequential (good for “all positive” heatmaps too)
          updateColourInput(session, "low_color",  value = "#440154")  # dark purple
          updateColourInput(session, "mid_color",  value = "#21918C")  # teal
          updateColourInput(session, "high_color", value = "#FDE725")  # yellow
        }
      })
      
      
      
      #### ---- Reset buttons for Plot settings tabs ---- ####
      
      # Colors tab
      observeEvent(input$reset_colors, {
        updateSelectInput(session, "palette_preset", selected = "default")
        
        updateColourInput(session, "low_color",  value = "#4575b4")
        updateColourInput(session, "mid_color",  value = "#FFFFFF")
        updateColourInput(session, "high_color", value = "#d73027")
        
        updateColourInput(session, "panel_bg_color", value = "#D3D3D3")
        updateColourInput(session, "strip_bg_color", value = "#3483d1")
        updateColourInput(session, "strip_text_color", value = "black")
        
        updateCheckboxInput(session, "tile_border_show", value = TRUE)
        updateColourInput(session, "tile_border_color", value = "white")
        updateNumericInput(session, "tile_border_size", value = 0.2)
      })
      
      
      # Text Sizes tab
      observeEvent(input$reset_text_sizes, {
        updateNumericInput(session, "strip_text_size",    value = 16)
        updateNumericInput(session, "axis_text_x_size",   value = 12)
        updateNumericInput(session, "axis_text_y_size",   value = 12)
        updateNumericInput(session, "axis_title_size",    value = 20)
        updateNumericInput(session, "legend_title_size",  value = 18)
        updateNumericInput(session, "legend_text_size",   value = 14)
        updateNumericInput(session, "axis_title_x_size",  value = 20)
        updateNumericInput(session, "axis_title_y_size",  value = 20)
        updateNumericInput(session, "plot_title_size",    value = 22)
        updateNumericInput(session, "plot_subtitle_size", value = 18)
        updateCheckboxInput(session, "plot_subtitle_bold", value = FALSE)
      })
      
      # Axis Settings tab
      observeEvent(input$reset_axis, {
        updateNumericInput(session, "axis_text_x_angle", value = 90)
      })
      
      # Legend Settings tab
      observeEvent(input$reset_legend, {
        updateNumericInput(session, "barwidth",  value = 15)
        updateNumericInput(session, "barheight", value = 1)
      })
      
      # Labels tab
      observeEvent(input$reset_labels, {
        updateTextInput(session, "x_axis_label",
                        value = "Number of fatty-acid carbon atoms")
        updateTextInput(session, "y_axis_label",
                        value = "Number of fatty-acid double bonds")
        updateTextInput(session, "main_title",
                        value = "Lipid Fold Changes by Class")
        updateTextInput(session, "sub_title",
                        value = "Groups being compared is")
        updateTextInput(session, "group_join",
                        value = "vs")
        updateCheckboxInput(session, "auto_subtitle_groups", value = TRUE)
      })
      
      # Layout tab
      observeEvent(input$reset_layout, {
        updateNumericInput(session, "facet_cols",      value = 3)
        updateRadioButtons(session, "layout_mode", selected = "auto")
        updateNumericInput(session, "plot_width_px",   value = 1100)
        updateNumericInput(session, "plot_height_px",  value = 3000)
        updateNumericInput(session, "panel_spacing_mm",  value = 2)
        updateNumericInput(session, "margin_top_mm",     value = 5)
        updateNumericInput(session, "margin_right_mm",   value = 5)
        updateNumericInput(session, "margin_bottom_mm",  value = 5)
        updateNumericInput(session, "margin_left_mm",    value = 5)
      })
      
      
      observeEvent(input$heatmap_click, {
        # 1. Get the clicked coordinates
        click <- input$heatmap_click
        
        # Return early if clicked outside or no plot exists
        if (is.null(click$x) || is.null(click$y)) return()
        
        # 2. Fetch the fully processed data DIRECTLY from the plot object
        plot_result <- heatmap_plot_data()
        req(plot_result$plot$data)
        plot_df <- plot_result$plot$data
        
        # 3. Match the click to the data
        clicked_carbon <- round(click$x)
        clicked_double <- round(click$y)
        clicked_facet  <- click$panelvar1
        
        # Find the specific lipid
        selected_lipid <- plot_df %>%
          dplyr::filter(
            Carbon == clicked_carbon,
            Double == clicked_double,
            if (!is.null(clicked_facet)) FacetClass == clicked_facet else TRUE
          )
        
        # If a unique lipid is found, show the modal
        if (nrow(selected_lipid) == 1) {
          lipid_name <- selected_lipid$Compound_Name
          
          # --- A. Prepare Data for Boxplot (Support Multiple Groups) ---
          num_group <- input$selected_group_for_numerator
          den_group <- input$selected_group_for_denominator
          
          # Helper to extract values for a specific lipid from MULTIPLE groups
          get_values_list <- function(group_names, lipid) {
            # Loop over every selected group name and bind rows
            res <- do.call(rbind, lapply(group_names, function(gn) {
              df <- values$grouped_data_frames[[gn]]
              # Find row with this lipid
              row_idx <- which(df$Compound_Name == lipid)
              if (length(row_idx) > 0) {
                # Extract numeric values
                val <- as.numeric(df[row_idx, -1]) 
                return(data.frame(Group = gn, Abundance = val))
              }
              return(NULL)
            }))
            return(res)
          }
          
          df_num <- get_values_list(num_group, lipid_name)
          df_den <- get_values_list(den_group, lipid_name)
          plot_data <- rbind(df_num, df_den)
          
          
          # --- B. Prepare Merged Isoform Info (NEW FEATURE) ---
          isoform_ui <- NULL
          
          # Check if merged_data_info exists (created in the outer scope) and has data
          if (!is.null(merged_data_info) && "Compound_Name" %in% colnames(merged_data_info)) {
            # Find the row for this specific lipid
            match_row <- merged_data_info[merged_data_info$Compound_Name == lipid_name, ]
            
            if (nrow(match_row) > 0 && "merged_molecules" %in% colnames(match_row)) {
              isoforms <- match_row$merged_molecules
              count    <- match_row$count
              
              # Create a nice UI block for the modal
              isoform_ui <- tagList(
                hr(),
                h4("Merged Isoform Information"),
                div(
                  style = "background-color: #f9f9f9; padding: 10px; border-radius: 5px; border: 1px solid #ddd;",
                  p(strong("Number of Isoforms Merged: "), count),
                  p(strong("Original Molecules: ")),
                  p(style = "word-wrap: break-word; font-family: monospace; color: #555;", isoforms)
                )
              )
            }
          }
          
          # --- C. Render Modal ---
          showModal(modalDialog(
            title = paste("Detail View:", lipid_name),
            
            # 1. The Box Plot
            renderPlot({
              req(plot_data)
              ggplot(plot_data, aes(x = Group, y = Abundance, fill = Group)) +
                geom_boxplot(alpha = 0.6, outlier.shape = NA) +
                geom_jitter(width = 0.2, size = 2) +
                theme_minimal(base_size = 14) +
                labs(
                  title = paste0("LogFC: ", round(selected_lipid$logFC, 3), 
                                 " | p-adj: ", formatC(selected_lipid$padj, format = "e", digits = 2)),
                  subtitle = paste("Carbon:", selected_lipid$Carbon, "| Double Bonds:", selected_lipid$Double),
                  y = "Abundance (Intensity)"
                ) 
            }),
            
            # 2. The New Isoform Info Section (only shows if data exists)
            isoform_ui,
            
            size = "m",
            easyClose = TRUE,
            footer = modalButton("Close")
          ))
        }
      })
      
      
      
      # Reactive expression to calculate lipid group summary and total lipid count
      lipid_summary <- reactive({
        lipid_group_df <- as.data.frame(table(group_lipids_by_group(data)$group)) 
        colnames(lipid_group_df) <- c("Lipid group", "Count")
        
        # Calculate and add percentage of total lipids
        lipid_group_df$`Percentage of Total` <- round((lipid_group_df$Count / sum(lipid_group_df$Count)) * 100, 2)
        
        return(lipid_group_df)  # Return the dataframe for use in other parts
      })
      
      # Function to generate lipid group summary and percentage for the table
      output$lipid_group_count <- DT::renderDataTable({
        lipid_group_df <- lipid_summary()  # Use the reactive expression
        
        # Render the table
        DT::datatable(lipid_group_df, options = list(pageLength = 5, autoWidth = TRUE))
      })
      
      # Render total lipids as a text output
      output$lipid_total <- renderText({
        lipid_group_df <- lipid_summary()  # Use the reactive expression
        lipidsum <- sum(lipid_group_df$Count)
        paste("Total lipid count in table (After data cleaning, and are not affect by threshold set in 'Lipid Visualization'):", lipidsum)
      })
      
      
      # Assume merged_data_info has columns: Compound_Name, merged_molecules, count
      # returned by merged_info_function(data)
      
      # render table with "Compound_Name", "Original.annotation", "logFC", "p_value", "padj"
      output$pValueTable <- renderDataTable({
        filtered_data <- reactiveFilteredData()
        req(data)  # We must have data
        
        # Ensure 'Compound_Name' exists in 'data'
        if (!"Compound_Name" %in% colnames(data)) {
          # FIX: Use [[1]] to get a vector, avoiding tibble/dataframe nested column issues
          data$Compound_Name <- data[[1]]  
        }
        
        # Ensure 'Compound_Name' exists in 'filtered_data'
        if (!"Compound_Name" %in% colnames(filtered_data)) {
          stop("'Compound_Name' column not found in 'filtered_data'")
        }
        
        # Check if 'Original annotation' exists in 'data' and rename
        if ("Original annotation" %in% colnames(data)) {
          colnames(data)[colnames(data) == "Original annotation"] <- "Original.annotation"
        }
        
        # Merge filtered_data with Original.annotation if it exists
        if ("Original.annotation" %in% colnames(data)) {
          merged_data <- merge(
            filtered_data,
            data[, c("Compound_Name", "Original.annotation")],
            by = "Compound_Name",
            all.x = TRUE
          )
        } else {
          merged_data <- filtered_data
        }
        
        # Merge in the merged_data_info if available
        if (!is.null(merged_data_info) && "Compound_Name" %in% colnames(merged_data_info)) {
          merged_data <- merge(
            merged_data,
            merged_data_info,
            by = "Compound_Name",
            all.x = TRUE
          )
        }
        
        # Determine which columns to show:
        columns_to_show <- c("Compound_Name", "logFC", "p_value", "padj")
        
        if ("Original.annotation" %in% colnames(merged_data)) {
          columns_to_show <- c("Compound_Name", "Original.annotation", columns_to_show)
        }
        
        if ("merged_molecules" %in% colnames(merged_data)) {
          # Include merged_molecules and count columns
          columns_to_show <- c("Compound_Name", "Original.annotation", "merged_molecules", "count", "logFC", "p_value", "padj")
        }
        
        # Create the final table to show
        dataTableToShow <- merged_data[, intersect(columns_to_show, colnames(merged_data)), drop = FALSE]
        
        # Round numeric columns if they exist
        numeric_cols <- intersect(c("logFC", "p_value", "padj"), colnames(dataTableToShow))
        dataTableToShow[numeric_cols] <- lapply(dataTableToShow[numeric_cols], function(x) round(x, 5))
        
        # Render the DataTable
        datatable(dataTableToShow, options = list(pageLength = 10, scrollX = TRUE))
      })
      
      
      
      # This table is smaler and does not contain the 'Original annotation' column, is used to split the screen with table and heatmap
      output$pValueTable_2 <- renderDataTable({
        filtered_data <- reactiveFilteredData()
        
        
        dataTableToShow <- filtered_data[, c("Compound_Name", "logFC", "p_value", "padj")]
        
        # Round 'logFC' and 'p_value' to the desired number of decimal places
        dataTableToShow$logFC <- round(dataTableToShow$logFC, 5)      # 5 decimal places for logFC
        dataTableToShow$p_value <- round(dataTableToShow$p_value, 5)  # 5 decimal places for p-value
        dataTableToShow$padj <- round(dataTableToShow$padj, 5)  # 5 decimal places for p-value
        
        
        # Render the selected data in a DataTable
        datatable(dataTableToShow, options = list(pageLength = 10, scrollX = TRUE))
      })
      
      
      base_dpi <- 72  # dpi used by Shiny's renderPlot (approx.)
      
      plot_dimensions <- reactive({
        plot_info <- heatmap_plot_data()
        req(plot_info$width, plot_info$height)  # these are in *pixels*
        
        # Physical size in inches as drawn in the app
        width_in  <- plot_info$width  / base_dpi
        height_in <- plot_info$height / base_dpi
        
        # Optional: clamp to something reasonable
        width_in  <- max(3, min(40, width_in))
        height_in <- max(3, min(40, height_in))
        
        list(width_in = width_in, height_in = height_in)
      })
      
      
      
      
      # Observe the action button to open the modal dialog
      observeEvent(input$download_heatmap_btn, {
        showModal(modalDialog(
          title = "Download Heatmap Image",
          
          # File Name Input
          textInput("modal_file_name", "Enter File Name", value = paste0("lipid_heatmap_", Sys.Date())),
          
          # Format Selection
          selectInput("modal_image_format", "Select Image Format", choices = c("PNG" = "png", "PDF" = "pdf", "JPEG" = "jpeg")),
          
          # --- UI CHANGE START ---
          # 1. Add 'max = 600' so the spinner stops there.
          numericInput("modal_image_dpi", "Image Resolution (DPI)", value = 300, min = 72, max = 600, step = 72),
          
          # 2. Add a helpful note so the user sees the difference immediately.
          tags$p(style = "color: #888; font-size: 12px; margin-top: -10px;", 
                 "Note: Maximum resolution for PNG/JPEG is 600 DPI."),
          # --- UI CHANGE END ---
          
          footer = tagList(
            modalButton("Cancel"),
            downloadButton("modal_download_heatmap", "Download")
          )
        ))
      })
      
      # ---- FIX: STRICT INPUT ENFORCEMENT ----
      # This observer watches what the user types. 
      # If they go above 600 for PNG/JPEG, it forces the number back down.
      
      observeEvent(c(input$modal_image_dpi, input$modal_image_format), {
        # Only run if the modal is open and input exists
        req(input$modal_image_dpi)
        
        # Define the safety limit
        max_safe_dpi <- 600
        
        # Check if we need to enforce the limit (Raster images only)
        is_vector <- tolower(input$modal_image_format) %in% c("pdf", "svg")
        
        if (!is_vector && input$modal_image_dpi > max_safe_dpi) {
          
          # 1. Snap the value back to 600 immediately
          updateNumericInput(session, "modal_image_dpi", value = max_safe_dpi)
          
          # 2. Show a polite, transient warning so they know why it changed
          showNotification(
            paste("Resolution capped at", max_safe_dpi, "DPI for this format."), 
            type = "warning", 
            duration = 3
          )
        }
      })
      # ---------------------------------------
      
      
      
      
      
      
      
      output$modal_download_heatmap <- downloadHandler(
        filename = function() {
          # Retrieve the name from the modal input
          base_name <- if (nzchar(input$modal_file_name)) input$modal_file_name else "heatmap_plot"
          
          # Combine user name with the selected extension
          paste0(base_name, ".", input$modal_image_format)
        },
        content = function(file) {
          hp   <- heatmap_plot_data()
          plot <- hp$plot
          
          dims <- plot_dimensions()
          
          
          # 1. Get the user's desired DPI
          user_dpi <- if (!is.null(input$modal_image_dpi) &&
                          !is.na(input$modal_image_dpi) &&
                          input$modal_image_dpi > 0) {
            input$modal_image_dpi
          } else {
            300
          }
          
          # 2. Apply limits based on file type
          # If it is a Raster image (PNG, JPEG), we cap it at 600 DPI to prevent server crashes.
          # If it is a Vector image (PDF, SVG), we allow the user's input (or default to 300) 
          # because vectors are math-based and won't consume RAM like pixels do.
          
          if (tolower(input$modal_image_format) %in% c("pdf", "svg")) {
            dpi <- user_dpi 
          } else {
            dpi <- min(user_dpi, 600) # <--- THE SAFETY CAP
          }
          
          ggsave(
            filename = file,
            plot     = plot,
            device   = input$modal_image_format,
            width    = dims$width_in,
            height   = dims$height_in,
            units    = "in",
            dpi      = dpi
          )
          
          removeModal() # Closes modal after download starts
        }
      )      
      
      
      
      
      # ---- Supplementary table (logFC + p + padj + annotation) ---------------
      supplementary_table <- reactive({
        filtered_data <- reactiveFilteredData()
        req(data)  # original/merged data available
        
        # Ensure 'Compound_Name' exists in 'data'
        if (!"Compound_Name" %in% colnames(data)) {
          data$Compound_Name <- data[, 1]  # assume first column is name
        }
        
        # Make sure original annotation column name is consistent
        if ("Original annotation" %in% colnames(data)) {
          colnames(data)[colnames(data) == "Original annotation"] <- "Original.annotation"
        }
        
        # Start from filtered data
        merged_data <- filtered_data
        
        # Add Original.annotation if present
        if ("Original.annotation" %in% colnames(data)) {
          merged_data <- merge(
            merged_data,
            data[, c("Compound_Name", "Original.annotation")],
            by = "Compound_Name",
            all.x = TRUE
          )
        }
        
        # Add merged_data_info (for merged isoforms) if available
        if (!is.null(merged_data_info) &&
            "Compound_Name" %in% colnames(merged_data_info)) {
          merged_data <- merge(
            merged_data,
            merged_data_info,
            by = "Compound_Name",
            all.x = TRUE
          )
        }
        
        # Decide which columns to show
        columns_to_show <- c("Compound_Name", "logFC", "p_value", "padj")
        
        if ("Original.annotation" %in% colnames(merged_data)) {
          columns_to_show <- c("Compound_Name", "Original.annotation", columns_to_show)
        }
        
        if ("merged_molecules" %in% colnames(merged_data)) {
          columns_to_show <- c("Compound_Name",
                               "Original.annotation",
                               "merged_molecules",
                               "count",
                               "logFC", "p_value", "padj")
        }
        
        # Keep only available columns
        dataTableToShow <- merged_data[, intersect(columns_to_show, colnames(merged_data)), drop = FALSE]
        
        # Round numeric columns
        numeric_cols <- intersect(c("logFC", "p_value", "padj"), colnames(dataTableToShow))
        dataTableToShow[numeric_cols] <- lapply(
          dataTableToShow[numeric_cols],
          function(x) round(x, 5)
        )
        
        dataTableToShow
      })
      
      # On-screen table
      output$pValueTable <- DT::renderDataTable({
        DT::datatable(
          supplementary_table(),
          options = list(pageLength = 10, scrollX = TRUE)
        )
      })
      
      
      
      # ---- Download supplementary table as CSV -------------------------------
      output$download_pvalues_csv <- downloadHandler(
        filename = function() {
          paste0("LipidHeatmap_supplementary_", Sys.Date(), ".csv")
        },
        content = function(file) {
          write.csv(supplementary_table(), file, row.names = FALSE)
        }
      )
      
      # ---- Download supplementary table as Excel (.xlsx) ---------------------
      output$download_pvalues_xlsx <- downloadHandler(
        filename = function() {
          paste0("LipidHeatmap_supplementary_", Sys.Date(), ".xlsx")
        },
        content = function(file) {
          # Needs: library(writexl)
          writexl::write_xlsx(supplementary_table(), path = file)
        }
      )
      
      
      
      
      
      
      #### upodate this with new features 
      # ---- Bundle heatmap style/layout settings into a list -------------------
      heatmap_settings <- reactive({
        list(
          # Thresholds & selection
          selected_lipid          = input$selected_lipid,
          logFC_input             = input$logFC_input,
          p_value_max             = input$p_value_max,
          p_value_adj             = input$p_value_adj,
          min_lipids_per_class    = input$min_lipids_per_class,
          
          # logFC scale & display
          selected_logfc_sclae_bar = input$selected_logfc_sclae_bar,
          logFC_scale_manual       = input$logFC_scale_manual,
          split_screen             = input$split_screen,
          show_grid                = input$show_grid,
          
          # significance overlay
          outline_sig        = input$outline_sig,
          sig_shape          = input$sig_shape,
          sig_metric         = input$sig_metric,
          sig_threshold      = input$sig_threshold,
          sig_outline_color  = input$sig_outline_color,
          sig_outline_size   = input$sig_outline_size,
          
          # color palette
          palette_preset     = input$palette_preset,
          low_color          = input$low_color,
          mid_color          = input$mid_color,
          high_color         = input$high_color,
          panel_bg_color     = input$panel_bg_color,
          strip_bg_color     = input$strip_bg_color,
          strip_text_color   = input$strip_text_color,
          tile_border_show   = input$tile_border_show,
          tile_border_color  = input$tile_border_color,
          tile_border_size   = input$tile_border_size,
          
          # text sizes & fonts
          strip_text_size    = input$strip_text_size,
          axis_text_x_size   = input$axis_text_x_size,
          axis_text_y_size   = input$axis_text_y_size,
          axis_title_size    = input$axis_title_size,
          legend_title_size  = input$legend_title_size,
          legend_text_size   = input$legend_text_size,
          axis_title_x_size  = input$axis_title_x_size,
          axis_title_y_size  = input$axis_title_y_size,
          plot_title_size    = input$plot_title_size,
          plot_subtitle_size = input$plot_subtitle_size,
          plot_subtitle_bold = input$plot_subtitle_bold,
          font_family        = input$font_family,
          
          # axis / legend
          axis_text_x_angle  = input$axis_text_x_angle,
          barwidth           = input$barwidth,
          barheight          = input$barheight,
          legend_side        = input$legend_side,
          
          # labels & titles
          x_axis_label       = input$x_axis_label,
          y_axis_label       = input$y_axis_label,
          main_title         = input$main_title,
          sub_title          = input$sub_title,
          group_join         = input$group_join,
          auto_subtitle_groups = input$auto_subtitle_groups,
          title_hjust        = input$title_hjust,
          subtitle_hjust     = input$subtitle_hjust,
          
          # layout
          facet_cols         = input$facet_cols,
          plot_width_px      = input$plot_width_px,
          plot_height_px     = input$plot_height_px,
          panel_spacing_mm   = input$panel_spacing_mm,
          margin_top_mm      = input$margin_top_mm,
          margin_right_mm    = input$margin_right_mm,
          margin_bottom_mm   = input$margin_bottom_mm,
          margin_left_mm     = input$margin_left_mm
        )
      })
      
      
      # ---- Export settings as .rds -------------------------------------------
      output$download_heatmap_settings <- downloadHandler(
        filename = function() {
          paste0("LipidHeatmap_settings_", Sys.Date(), ".rds")
        },
        content = function(file) {
          saveRDS(heatmap_settings(), file = file)
        }
      )
      
      
      
      # ---- Import settings from .rds and apply to inputs ---------------------
      observeEvent(input$upload_heatmap_settings, {
        req(input$upload_heatmap_settings$datapath)
        s <- readRDS(input$upload_heatmap_settings$datapath)
        if (!is.list(s)) return()
        
        # Helper: safely update if value exists in file
        safe_val <- function(name) {
          if (!is.null(s[[name]])) s[[name]] else NULL
        }
        
        # Thresholds & selection
        if (!is.null(safe_val("selected_lipid"))) {
          updateSelectizeInput(session, "selected_lipid",
                               selected = safe_val("selected_lipid"))
        }
        if (!is.null(safe_val("logFC_input")))
          updateNumericInput(session, "logFC_input",
                             value = safe_val("logFC_input"))
        if (!is.null(safe_val("p_value_max")))
          updateNumericInput(session, "p_value_max",
                             value = safe_val("p_value_max"))
        if (!is.null(safe_val("p_value_adj")))
          updateNumericInput(session, "p_value_adj",
                             value = safe_val("p_value_adj"))
        if (!is.null(safe_val("min_lipids_per_class")))
          updateNumericInput(session, "min_lipids_per_class",
                             value = safe_val("min_lipids_per_class"))
        
        # logFC scale & display
        if (!is.null(safe_val("selected_logfc_sclae_bar")))
          updateRadioButtons(session, "selected_logfc_sclae_bar",
                             selected = safe_val("selected_logfc_sclae_bar"))
        if (!is.null(safe_val("logFC_scale_manual")))
          updateNumericInput(session, "logFC_scale_manual",
                             value = safe_val("logFC_scale_manual"))
        if (!is.null(safe_val("split_screen")))
          updateCheckboxInput(session, "split_screen",
                              value = safe_val("split_screen"))
        if (!is.null(safe_val("show_grid")))
          updateCheckboxInput(session, "show_grid",
                              value = safe_val("show_grid"))
        
        # significance overlay
        if (!is.null(safe_val("outline_sig")))
          updateCheckboxInput(session, "outline_sig",
                              value = safe_val("outline_sig"))
        if (!is.null(safe_val("sig_shape")))
          updateRadioButtons(session, "sig_shape",
                             selected = safe_val("sig_shape"))
        if (!is.null(safe_val("sig_metric")))
          updateRadioButtons(session, "sig_metric",
                             selected = safe_val("sig_metric"))
        if (!is.null(safe_val("sig_threshold")))
          updateNumericInput(session, "sig_threshold",
                             value = safe_val("sig_threshold"))
        if (!is.null(safe_val("sig_outline_color")))
          colourpicker::updateColourInput(session, "sig_outline_color",
                                          value = safe_val("sig_outline_color"))
        if (!is.null(safe_val("sig_outline_size")))
          updateNumericInput(session, "sig_outline_size",
                             value = safe_val("sig_outline_size"))
        
        # color palette & tiles
        if (!is.null(safe_val("palette_preset")))
          updateSelectInput(session, "palette_preset",
                            selected = safe_val("palette_preset"))
        if (!is.null(safe_val("low_color")))
          colourpicker::updateColourInput(session, "low_color",
                                          value = safe_val("low_color"))
        if (!is.null(safe_val("mid_color")))
          colourpicker::updateColourInput(session, "mid_color",
                                          value = safe_val("mid_color"))
        if (!is.null(safe_val("high_color")))
          colourpicker::updateColourInput(session, "high_color",
                                          value = safe_val("high_color"))
        if (!is.null(safe_val("panel_bg_color")))
          colourpicker::updateColourInput(session, "panel_bg_color",
                                          value = safe_val("panel_bg_color"))
        if (!is.null(safe_val("strip_bg_color")))
          colourpicker::updateColourInput(session, "strip_bg_color",
                                          value = safe_val("strip_bg_color"))
        if (!is.null(safe_val("strip_text_color")))
          colourpicker::updateColourInput(session, "strip_text_color",
                                          value = safe_val("strip_text_color"))
        if (!is.null(safe_val("tile_border_show")))
          updateCheckboxInput(session, "tile_border_show",
                              value = safe_val("tile_border_show"))
        if (!is.null(safe_val("tile_border_color")))
          colourpicker::updateColourInput(session, "tile_border_color",
                                          value = safe_val("tile_border_color"))
        if (!is.null(safe_val("tile_border_size")))
          updateNumericInput(session, "tile_border_size",
                             value = safe_val("tile_border_size"))
        
        # text sizes & fonts
        if (!is.null(safe_val("strip_text_size")))
          updateNumericInput(session, "strip_text_size",
                             value = safe_val("strip_text_size"))
        if (!is.null(safe_val("axis_text_x_size")))
          updateNumericInput(session, "axis_text_x_size",
                             value = safe_val("axis_text_x_size"))
        if (!is.null(safe_val("axis_text_y_size")))
          updateNumericInput(session, "axis_text_y_size",
                             value = safe_val("axis_text_y_size"))
        if (!is.null(safe_val("axis_title_size")))
          updateNumericInput(session, "axis_title_size",
                             value = safe_val("axis_title_size"))
        if (!is.null(safe_val("legend_title_size")))
          updateNumericInput(session, "legend_title_size",
                             value = safe_val("legend_title_size"))
        if (!is.null(safe_val("legend_text_size")))
          updateNumericInput(session, "legend_text_size",
                             value = safe_val("legend_text_size"))
        if (!is.null(safe_val("axis_title_x_size")))
          updateNumericInput(session, "axis_title_x_size",
                             value = safe_val("axis_title_x_size"))
        if (!is.null(safe_val("axis_title_y_size")))
          updateNumericInput(session, "axis_title_y_size",
                             value = safe_val("axis_title_y_size"))
        if (!is.null(safe_val("plot_title_size")))
          updateNumericInput(session, "plot_title_size",
                             value = safe_val("plot_title_size"))
        if (!is.null(safe_val("plot_subtitle_size")))
          updateNumericInput(session, "plot_subtitle_size",
                             value = safe_val("plot_subtitle_size"))
        if (!is.null(safe_val("plot_subtitle_bold")))
          updateCheckboxInput(session, "plot_subtitle_bold",
                              value = safe_val("plot_subtitle_bold"))
        if (!is.null(safe_val("font_family")))
          updateSelectInput(session, "font_family",
                            selected = safe_val("font_family"))
        
        # axis / legend
        if (!is.null(safe_val("axis_text_x_angle")))
          updateNumericInput(session, "axis_text_x_angle",
                             value = safe_val("axis_text_x_angle"))
        if (!is.null(safe_val("barwidth")))
          updateNumericInput(session, "barwidth",
                             value = safe_val("barwidth"))
        if (!is.null(safe_val("barheight")))
          updateNumericInput(session, "barheight",
                             value = safe_val("barheight"))
        if (!is.null(safe_val("legend_side")))
          updateSelectInput(session, "legend_side",
                            selected = safe_val("legend_side"))
        
        # labels & titles
        if (!is.null(safe_val("x_axis_label")))
          updateTextInput(session, "x_axis_label",
                          value = safe_val("x_axis_label"))
        if (!is.null(safe_val("y_axis_label")))
          updateTextInput(session, "y_axis_label",
                          value = safe_val("y_axis_label"))
        if (!is.null(safe_val("main_title")))
          updateTextInput(session, "main_title",
                          value = safe_val("main_title"))
        if (!is.null(safe_val("sub_title")))
          updateTextInput(session, "sub_title",
                          value = safe_val("sub_title"))
        if (!is.null(safe_val("group_join")))
          updateTextInput(session, "group_join",
                          value = safe_val("group_join"))
        if (!is.null(safe_val("auto_subtitle_groups")))
          updateCheckboxInput(session, "auto_subtitle_groups",
                              value = safe_val("auto_subtitle_groups"))
        if (!is.null(safe_val("title_hjust")))
          updateNumericInput(session, "title_hjust",
                             value = safe_val("title_hjust"))
        if (!is.null(safe_val("subtitle_hjust")))
          updateNumericInput(session, "subtitle_hjust",
                             value = safe_val("subtitle_hjust"))
        
        # layout
        if (!is.null(safe_val("facet_cols")))
          updateNumericInput(session, "facet_cols",
                             value = safe_val("facet_cols"))
        if (!is.null(safe_val("plot_width_px")))
          updateNumericInput(session, "plot_width_px",
                             value = safe_val("plot_width_px"))
        if (!is.null(safe_val("plot_height_px")))
          updateNumericInput(session, "plot_height_px",
                             value = safe_val("plot_height_px"))
        if (!is.null(safe_val("panel_spacing_mm")))
          updateNumericInput(session, "panel_spacing_mm",
                             value = safe_val("panel_spacing_mm"))
        if (!is.null(safe_val("margin_top_mm")))
          updateNumericInput(session, "margin_top_mm",
                             value = safe_val("margin_top_mm"))
        if (!is.null(safe_val("margin_right_mm")))
          updateNumericInput(session, "margin_right_mm",
                             value = safe_val("margin_right_mm"))
        if (!is.null(safe_val("margin_bottom_mm")))
          updateNumericInput(session, "margin_bottom_mm",
                             value = safe_val("margin_bottom_mm"))
        if (!is.null(safe_val("margin_left_mm")))
          updateNumericInput(session, "margin_left_mm",
                             value = safe_val("margin_left_mm"))
      })
      
      
      
      
      # Message shown when hovering over Original data and merged data.
      observe({
        addTooltip(session, "selected_dataset", 
                   "Choose 'Original Data' to work with the data as it was initially collected. Select 'Merged Data' for a combined dataset.", 
                   placement = "bottem", 
                   trigger = "hover")
      })
      
      # Message shown when hovering over logFC. 
      observe({
        addTooltip(session, "logFC_input_ui", 
                   "Displays lipids where the absolute value of logFC is greater than or equal to the threshold. For example, entering '1' will include lipids with logFC ≥ 1 or logFC ≤ -1.", 
                   placement = "bottom", 
                   trigger = "hover")
      })
      
      
      # Tooltip for p-value max input
      observe({
        addTooltip(session, "p_value_max_ui", 
                   "Displays lipids where the p-value is less than or equal to the threshold.", 
                   placement = "bottom", 
                   trigger = "hover")
      })
      
      # Tooltip for p-value adjusted input
      observe({
        addTooltip(session, "p_value_adj", 
                   "Displays lipids where the adjusted p-value is less than or equal to the threshold.", 
                   placement = "bottom", 
                   trigger = "hover")
      })
      
      # Tooltip for minimum lipids per class input
      observe({
        addTooltip(session, "min_lipids_per_class_ui", 
                   "Includes lipid classes that have at least the specified minimum number of lipids.", 
                   placement = "bottom", 
                   trigger = "hover")
      })
      
      # Tooltip for logFC scale bar input
      observe({
        addTooltip(session, "selected_logfc_sclae_bar", 
                   "Select 'Dynamic' to use the dynamic range of logFC values, 
                   min and max of the logFC will then be set as the scale bar. 
                   Select 'Manual' to specify a custom range.", 
                   placement = "bottom", 
                   trigger = "hover")
      })
      
      # Shows which groups is selected for the logFC calculation in the 'Heatmap visualization' tab.
      output$selected_groups_heatmap_text <- renderUI({
        req(input$selected_group_for_numerator, input$selected_group_for_denominator)
        
        # Collapse names if multiple are selected
        num_text <- paste(input$selected_group_for_numerator, collapse = " + ")
        den_text <- paste(input$selected_group_for_denominator, collapse = " + ")
        
        withMathJax(HTML(paste0(
          "<p>Data being compared is:</p>",
          "$$\\log_2\\left( \\frac{\\text{mean of (", num_text,
          ")} + 10^{-6}}{\\text{mean of (", den_text,
          ")} + 10^{-6}} \\right)$$"
        )))
      })
      
      
      
      
      
    })
  }) # This finishes the first 'observeEvent' when 'Run data processing' is clicked
  
  
  # Generate a nice summary table for the modal
  output$cleaning_summary_ui <- renderUI({
    req(values$cleaning_stats)
    stats <- values$cleaning_stats
    
    # Calculate percentages
    pct_invalid <- round((stats$invalid / stats$start) * 100, 1)
    pct_final   <- round((stats$final / stats$start) * 100, 1)
    
    tagList(
      h4("Data Processing Statistics"),
      HTML(paste0(
        "<table class='table table-condensed' style='width:100%; font-size:14px;'>",
        "<tr style='background-color: #f9f9f9;'><td><strong>Total Imported Rows</strong></td><td style='text-align:right;'><strong>", stats$start, "</strong></td></tr>",
        
        "<tr><td>Rows Removed (Invalid Format)</td><td style='text-align:right; color:red;'>-", stats$invalid, " (", pct_invalid, "%)</td></tr>",
        
        "<tr><td><i>Rows Remaining after Cleaning</i></td><td style='text-align:right;'>", stats$valid, "</td></tr>",
        
        # Only show merge loss if it actually happened
        if(stats$merged_loss > 0) {
          paste0("<tr><td>Rows Collapsed (Isobaric Merging)</td><td style='text-align:right; color:orange;'>-", stats$merged_loss, "</td></tr>")
        } else { "" },
        
        "<tr style='border-top: 2px solid #333; background-color: #e6eef7;'><td><strong>Final Rows Available</strong></td><td style='text-align:right;'><strong>", stats$final, " (", pct_final, "%)</strong></td></tr>",
        "</table>"
      ))
    )
  })
  
  # Outside of the observeEvent, based on whether runProcessClicked is TRUE or FALSE, the message display will be placed on this: 
  # For the first message, which is placed in the 'Lipid Heatmap' tab.
  output$table_message_1 <- renderUI({
    if (!values$runProcessClicked) {
      HTML('<p>Make sure sequences file is uploaded, when uploaded: Press "Run Data Processing" to get a display of data</p>')
    }
  })
  
  # For the second message, which is placed in the 'Table' tab.
  output$table_message_2 <- renderUI({
    if (!values$runProcessClicked) {
      HTML('<p>Make sure sequences file is uploaded, when uploaded: Press "Run Data Processing" to get a display of data</p>')
    }
  })
  
  # Outside of the observeEvent, so the message both are shown before and after runProcessClicked is clicked. 
  observe({
    addTooltip(session, "selected_dataset", 
               "Choose 'Original Data' to work with the data as it was initially collected, all sum isoforms is within the data. Select 'Merged Data' for a combined dataset, meaning isoforms lipids are summed togehter.", 
               placement = "bottom", 
               trigger = "hover")
  })
  
  # User guide inside 'Heatmap'
  observeEvent(input$show_lipid_info, {
    showModal(modalDialog(
      title = "Lipid Summary",
      textOutput("lipid_total"),  # Display the total number of lipids
      
      
      dataTableOutput("lipid_group_count"),  # Lipid group count table
      
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  })
  
  observeEvent(input$show_lipid_cal, {
    showModal(modalDialog(
      title = "Lipid Calculation",
      div(
        tags$b("logFC: "), 
        withMathJax("$$\\log_2\\left( \\frac{\\text{mean of group numerator} + 10^{-6}}{\\text{mean of group denominator} + 10^{-6}} \\right)$$")
      ),
      div(
        tags$b("logFC Explanation: "), 
        "+10^-6 is added to avoid division by zero. The logFC is calculated for each lipid, 
      comparing the mean of the numerator group to the mean of the denominator group, 
      ensuring all sample values are taken into account."
      ),
      div(
        tags$b("p-value: "), 
        "The p-value is calculated using Welch’s t-test, comparing the raw data between the two groups for each lipid. 
      The data used is not filtered by p-value or logFC thresholds beforehand, ensuring an unbiased comparison."
      ),
      div(
        tags$b("Adjusted p-value (p-adj): "), 
        "P-values are adjusted for multiple comparisons using the Benjamini-Hochberg (BH) method. 
      This controls the false discovery rate (FDR), reducing the likelihood of false positives when testing multiple lipids simultaneously."
      ),
      
      div(
        tags$b("Packages Used: "),
        "This analysis utilizes the 'lipidomeR' package version 0.1.2."
      ),
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  })
  
  # Render the datatable of removed_data
  output$lipid_remove_table <- DT::renderDataTable({
    req(input$show_lipid_remove, values$removed_data) # Ensures button has been clicked and data exists
    DT::datatable(
      values$removed_data,
      options = list(pageLength = 5, autoWidth = TRUE, scrollX = TRUE)
    )
  })
  
  # Show the "Wise" modal dialog
  observeEvent(input$show_lipid_remove, {
    showModal(modalDialog(
      title = "Lipid Filtration Summary", # Fixed spelling
      size = "l",                         # Made it 'large' to fit content better
      
      # 1. The new wise summary table
      uiOutput("cleaning_summary_ui"),
      
      hr(),
      
      # 2. The details of what was removed
      h4("Details: Rows Removed (Invalid Format)"),
      p("The following rows were removed because their names in the first column did not match the required 'Class(C:D)' format (e.g., 'PC(34:1)')."),
      DT::dataTableOutput("lipid_remove_table"),
      
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  })
  
  observeEvent(input$df_explain, {
    showModal(modalDialog(
      title = "Lipid Data Frames",
      div(
        tags$b("Original vs Merged Data"),
        tags$p("In 'Original data', every molecular feature is shown separately. This includes isobaric species—molecules that share the same mass but differ in structure. Lipidomics datasets often contain thousands of lipids, where even subtle differences (such as double bond positions) matter."),
        tags$p("For example, consider the lipids:"),
        tags$ul(
          tags$li("DG(18:1(9Z)/20:3(8Z,11Z,14Z)/0:0)[iso2]"),
          tags$li("DG(18:0/20:4(5Z,8Z,11Z,14Z)/0:0)[iso2]"),
          tags$p("These lipids share the same sum composition (DG(38:4)) but differ in structure and abundance.")
        ),
        
        tags$p("Although both have the same mass (m/z 644.537975), their structures and abundances differ. In 'Original data', these would appear as DG_1(38:4) and DG_2(38:4), maintaining each unique identity since the program only supports the X(C:D) notation."),
        
        tags$p("In contrast,'Merged data'combines these isobaric species into a single entry (DG(38:4)), summing their abundances and removing the structural distinctions that existed in the original data."),
        
        tags$p("References:"),
        tags$ul(
          tags$li(tags$a(href = "https://www.lipidmaps.org/databases/lmsd/LMGL02010110", "DG 18:1_20:3")),
          tags$li(tags$a(href = "https://www.lipidmaps.org/databases/lmsd/LMGL02010111", "DG 18:0_20:4"))
        ),
        tags$p("To learn more about these formats, please visit the ## WILL BE ADDED I MAIN_SERVER",
               tags$a(href = "http://documentation_link_here_(will_come_in_main_server", "documentation page"), "."),
      ),
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  })
  
  observeEvent(input$lipid_contact, {
    showModal(
      modalDialog(
        title = "Contact Information",
        div(
          tags$p(tags$b("Lipid Heatmap")),
          tags$p("This program is written in R and Shiny, and is designed to help researchers and students to analyze lipidomics data."),
          tags$p("It is a part of the Bachelor's thesis project at the University of Southern Denmark, and is developed by Jakob R. Hartvig. BS.c. in Biomedicine"), 
          tags$p("Multiple datasets have been tested—both newly generated and previously published—to ensure that the program works as intended."),
          
          tags$p("Feel free to use, modify, and distribute this tool under the terms of its open-source license. If you publish results obtained with this tool, 
                 a citation or acknowledgment would be greatly appreciated."), 
          tags$p("The program is open-source and can be found on Metabolink GitHub:"),
          tags$p(tags$b("If you have any questions, bug finds or concerns, please get in touch:")),
          tags$ul(
            tags$li("Jakob R. Hartvig"),
            tags$li("Email: ", tags$a(href = "mailto:jahar21@student.sdu.dk", "jahar21@student.sdu.dk")),
            tags$li("If there is no response within two to three business days, please try: ",
                    tags$a(href = "mailto:jakobhartvigprivat@gmail.com", "jakobhartvigprivat@gmail.com"),
            ),
            tags$p("I welcome suggestions, feedback, and contributions from the community!"),
            tags$p("Thank you for using Lipid Heatmap!"),
            tags$p("Best regards, Jakob R. Hartvig"),
            
            
            
            tags$svg(
              width = "120px", height = "140px", viewBox = "0 0 120 140",
              style = "display:block; margin:auto;",
              
              # Define a linear gradient for the droplet (from bright yellow at the top to warm pink at the bottom)
              tags$defs(
                tags$linearGradient(
                  id = "funGrad", x1 = "0%", y1 = "0%", x2 = "0%", y2 = "100%",
                  tags$stop(offset = "0%", style = "stop-color:#fdf21c;stop-opacity:1"), # Bright yellow top
                  tags$stop(offset = "100%", style = "stop-color:#ff7d7d;stop-opacity:1") # Warm pink bottom
                )
              ),
              
              # Draw a droplet shape
              tags$path(
                d = "M60,10 
         C 20,10 0,50 60,120 
         C120,50 100,10 60,10 Z",
                fill = "url(#funGrad)",
                stroke = "#333",
                `stroke-width` = 2
              ),
              
              # Add two eyes (small black circles)
              tags$circle(cx="50", cy="50", r="4", fill="#333"),
              tags$circle(cx="70", cy="50", r="4", fill="#333"),
              
              # Add a smiling mouth using a path (a simple arc)
              tags$path(
                d = "M45,65 Q60,80 75,65", 
                fill = "transparent",
                stroke = "#333",
                `stroke-width` = 3,
                `stroke-linecap` = "round"
              ),
              
              # Add the text "Lipid" below the droplet in a bright color
              tags$text(
                "LIPIDS",
                x = "50%", y = "131",
                `text-anchor` = "middle",
                fill = "#ff4f4f",
                style = "font-family:sans-serif; font-size:22px; font-weight:bold;"
              )
            )
            
            
            
          ),
        ),
        easyClose = TRUE,
        footer = modalButton("Close")
      )
    )
  }) #### End of all lipid heatmap code for server.r 
  
  
  
  
  
  
})