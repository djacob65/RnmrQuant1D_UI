#------------------------------------------------
# ID ui.R
# Project: RnmrQuant1D
# (C) 2026 - D. JACOB - INRAE
#------------------------------------------------

# Block context menu if not DEV
HEAD_JS <- ifelse( !DEV, 
	'document.addEventListener(\'contextmenu\',function(e){e.preventDefault();});',
	''
)

passwdInput <- function(inputId, label) {
	tagList(
		tags$label(label),
		tags$input(id = inputId, type="password", value="", class="form-control")
	)
}

#---------------------
# User Interface
#---------------------

# Define UI for dataset viewer app ----
ui <- fluidPage(
	#theme = bslib::bs_theme(version = BSVERSION),

	# Custom CSS Styles
	tags$head(
		tags$link(rel="icon", href="images/favicon.ico"),
		tags$link(rel="stylesheet", type="text/css",href="style.css"),
		tags$script(HTML(HEAD_JS)),
        tags$script(type="text/javascript", src = "js/md5.js"),                 # MD5 encoding
		tags$script(type="text/javascript", src = "js/passwdInputBinding.js"),  # password Input widget
		tags$script(type="text/javascript", src = "js/tools.js")                # general routines
	),

	shinyjs::useShinyjs(debug = TRUE, html = FALSE),

	# App title
	withTags(
		table(
			tr(td(width = "15",""), td(img(src="images/favicon.ico", height = 40, width = 50)),
				td(width = "10px",""), td(titlePanel(HTML(TITLE))),
				td(style="width: 30px;",""),
				td(class="title", htmlOutput("title"))
			)
		)
	),

	# The overlay, displayed as soon as the HTML loads, even before the Shiny connection is established
	tags$div(id = "loading-overlay", tags$div(class = "spinner"), tags$p("Loading application...")),

	# Main Content
	tags$div(class="glob",

	conditionalPanel(condition="output.SessInit==0",
		# Login page as Front page
		fluidRow(
			tags$br(),
			withTags(table(align="center",
				tr(td(colspan=4,br(), br(), hr(), br())),
				tr(td(style="width: 1px;",""),
					td(style="width: 600px;",
						a(img(src="images/logo.png"),href=conf$URL_WEBSITE, target="_blank"), br(),
						p( h2("Interactive tool dedicated to quantification ", br(),
						"from 1D NMR spectra, including peak fitting", br(),
						"and calibration using standard spectra."))
					),
					td(style="width: 50px;",""),
					td(valign="top", style="width: 400px;", div(class = "login",
						## Login module;
						wellPanel(
							textInput("userName", "Email:"),
							passwdInput("passwd", "Password:"),
							br(),
							actionButton("Login", "Log in")
						),
						div(class="passerr", textOutput("pass"))
					))
				),
				tr(td( colspan=3, br() ), td( bsAlert("ErrorAlert") ) ),
				tr(td( colspan=4, br(), hr() )),
				tr(td(colspan=4, align="center", a(img(src="images/INRAE_logo.png", height = 20), href="http://www.inrae.fr/en/", target="_blank") ))
			))
		)
	),

	conditionalPanel(condition="output.SessInit==1",

	# Step 1 - File selection
		conditionalPanel(condition="output.fileUploaded==0",
			mainPanel(width=12, tabsetPanel(id = "intabs",
		#-----------------------------------------------
		# Upload
		#-----------------------------------------------
				tabPanel('Upload', tags$div(class="tabs",
					fluidRow(column(3,
						tags$br(),tags$br(),
						selectInput("vendor", "Instrument/Vendor/Format:",  selectVendor, selected = "sinput"),
						tags$br(),
						conditionalPanel(condition="output.FormatSelected==1",
							fileInput( 'zipfile', 'ZIP file', accept = ZIPMINE )
						),
						tags$br(),
						conditionalPanel(condition="output.ZipUploaded==1",
							fileInput( 'samplefile', 'Samples file (Tabular format or XLSX)', accept = c( '.tsv', '.txt', '.xlsx' ) ),
							tags$br(),
							checkboxInput("onlyintg", "Only integration", FALSE)
						),
						conditionalPanel(condition="output.ZipUploaded==1 && output.allUploaded==0",
							conditionalPanel(condition="input.onlyintg",
								bsButton("goButton", label = "Import", style="info", icon = icon("file-import")),
								bsButton("resetBtn1", label = "Reset", style="info", disabled = FALSE),
							),
							conditionalPanel(condition="!input.onlyintg",
								bsButton("resetBtn1", label = "Reset", style="info", disabled = FALSE)
							)
						),
						conditionalPanel(condition="output.ZipUploaded==1 && output.allUploaded==0",
								tags$br(), tags$br(),
								downloadButton("exportTMPL", "Export Template", class="expbtn")
						),
						conditionalPanel(condition="output.allUploaded==1",
							bsButton("goButton", label = "Import", style="info", icon = icon("file-import")),
							bsButton("resetBtn1", label = "Reset", style="info", disabled = FALSE)
						),
						tags$br(), tags$br(),
						tags$div( id="waitbox1", class="waitbox", style="display: none;"),
						tags$br(), tags$br()
					),
					column(9,
						tags$br(), tags$a(
							href = "images/workflow.png", target = "_blank",
							img(src="images/workflow.png", width = 650)
						)
					)),
					column(12, bsAlert("AlertUpLoad"))
				)),
		#-----------------------------------------------
		# Help
		#-----------------------------------------------
				tabPanel("Help", tags$div(class="tabs",
					div(class = "markdown-body", includeMarkdown("www/help.md"))
				))
			))
		),

	# Step 2 - Core of the application
		conditionalPanel(condition="output.fileUploaded==1 && output.fileProcessed==1", column(12,
			mainPanel(width=12, tabsetPanel(id = "outtabs",

		#-----------------------------------------------
		# Samples
		#-----------------------------------------------
				tabPanel('Samples', value = "inpfiles", tags$div(class="tabs",
					column(12,
						verbatimTextOutput("zipLog"),
						DTOutput("sampleTable"),
						bsButton("samplesReset", label = "Reset", style="info", disabled = FALSE)
					),
					tags$br(), tags$br(),tags$br(), tags$br()
				)),

		#-----------------------------------------------
		# Integration
		#-----------------------------------------------
				tabPanel('Integration', value = "intg", tags$div(class="tabs",
					tags$br(), tags$br(),
					fluidRow(column(4,
						fluidRow( column(9,
							selectInput("sequence", "Sequence (PULSE)", choices = NULL, width = "100%"),
							tags$br()
						)),
						conditionalPanel(condition = "!input.externalIntg",
							fluidRow(
								column(9,
									selectInput("intgprofile", "Quantification profile", choices = NULL, width = "100%")),
								column(3, style = "margin-top: 28px;",
									bsButton("viewIntgBtn", label = "View", style="info", disabled = FALSE))
							)
						),
						conditionalPanel(condition = "input.externalIntg",
							fluidRow(
								column(9,
									fileInput(inputId = "externIntgFile", label = "Quantification profile", placeholder = "No selected profile", 
										width = "100%", accept = c( '.tsv', '.txt', '.xlsx' ))
								),
								column(3, style = "margin-top: 28px;",
									bsButton("viewIntgBtn", label = "View", style="info", disabled = FALSE)
								)
							)
						),
						checkboxInput("externalIntg", "External profile", value = FALSE)
					),
					column(8,
						div( 
							selectInput(inputId = "listcmpds", label = "(Un)Select Compounds", width="100%",
								choices = c(), selected = NULL, multiple = TRUE),
							bsButton("intgInvBtn", label = "Invert selection", style="info", disabled = FALSE)
						)
					)),
					column(12, tags$br(), tags$br()),
					column(12,
						div( 
							selectInput( inputId = "listsamples", width="100%", label   = "(Un)Select Samples",
								choices = c(), selected = NULL, multiple = TRUE)
						),
						div( style="margin-top: -15px;", fluidRow(
							column(2, textInput("intgpattern", label = "", value = "", placeholder="Regexp pattern for sample selection")),
							column(3, div( class="selsample", verbatimTextOutput("selintg")))
						))

					),
					column(12,
						tags$br(), tags$br(),
						fluidRow(
							conditionalPanel(condition="output.running==0 && output.endIntg==0",
								bsButton("intgButton", label = "Launch Integration", style="info", icon = icon("rocket")),
							),
							conditionalPanel(condition="output.running==0 && output.endIntg==1",
								bsButton("intgButton", label = "Launch Integration", style="info", icon = icon("rocket")),
								downloadButton("exportWBintg", "Export Workbook", class="expbtn"),
								bsButton("intgReset", label = "Reset", style="info", disabled = TRUE),
								tags$div( id="waitbox2", class="waitbox", style="display: none;")
							),
							conditionalPanel(condition="output.running==1",
								bsButton("intgButton", label = "Launch Integration", style="info", icon = icon("rocket")),
								bsButton("intgStop", label = "Stop", style="danger", icon = icon("circle-stop"))
							)
						)
					),
					column(12, tags$br(), bsAlert("AlertIntg")),
					column(12,
						tags$br(),
						conditionalPanel(condition="output.running==1", tags$div(id="progressbar",
							HTML('<table border=0 CELLPADDING=0 CELLSPACING=0>
								<tr><td colspan=2 style="font-weight:bold;"><span id="pbtitle"></span></td></tr>
								<tr><td id="pbleft" style="background-color: #337ab7; width: 0px; height: 10px;"></td>
									<td id="pbright" style="background-color: #dedede; width: 700px; height: 10px;"></td>
									<td style="font-size:10pt;text-decoration:none;font-weight:bold;">&nbsp;<span id="pbval">0</span>%</td>
								</tr></table>')
						)),
						verbatimTextOutput("outIntg"),
						verbatimTextOutput("outIntg2"),
						tags$br(), tags$br(), tags$br(), tags$br()
					)
				)),

		#-----------------------------------------------
		# Calibration
		#-----------------------------------------------
				tabPanel('Calibration', value = "calib", tags$div(class="tabs",
					tags$br(), tags$br(),
					conditionalPanel(condition="output.fileQCQS==1", column(12,
						fluidRow(column(3,
							selectInput(inputId = "sequence2", label = "Sequence (PULSE)", choices = NULL, width = "100%"),
							fluidRow(
								column(6, checkboxInput("deconv", "Peak fitting", FALSE)),
								column(6, checkboxInput("optphc1", "first-order phasing", FALSE))
							)
						),
						column(3,
							numericInput(inputId = "thresfP", label = "CV threshold %", value = 6, width = "100%"),
							checkboxInput("qbl", "Baseline Correction", TRUE)
						),
						column(3,
							conditionalPanel(condition = "!input.externalCalib",
								fluidRow(
									column(9,
										selectInput("calibprofile", "Calibration profile", choices = NULL, width = "100%")),
									column(3, style = "margin-top: 28px;",
										bsButton("viewCalibBtn", label = "View", style="info", disabled = FALSE))
								)
							),
							conditionalPanel(condition = "input.externalCalib",
								fluidRow(
									column(9,
										fileInput(inputId = "externCalibFile", label = "Calibration profile", placeholder = "No selected profile", 
											width = "100%", accept = c( '.tsv', '.txt', '.xlsx' ))
									),
									column(3, style = "margin-top: 28px;",
										bsButton("viewCalibBtn", label = "View", style="info", disabled = FALSE)
									)
								)
							),
							checkboxInput("externalCalib", "External profile", value = FALSE)
						)),
						column(12,
							tags$br(),
							bsButton("calibButton", label = "Launch Calibration", style="info", icon = icon("rocket")),
							bsButton("logButton", label = "Log", style="info", disabled = TRUE),
							bsButton("calibReset", label = "Reset", style="info", disabled = TRUE)
						),
						column(12,
							tags$div(id="pb_calib", tags$br(),
								HTML('&nbsp;<span style="font-size:12pt;color:blueviolet;font-weight:bold;" id="calibmsg"></span>')
							)
						)
					)),
					column(12, tags$br(), bsAlert("AlertCalib")),
					column(12,
						tags$br(),
						withSpinner(verbatimTextOutput("outCalib"), type=5),
						tags$br(),
						withSpinner(uiOutput("outPulcon"), type=5),
						tags$br(),
						withSpinner(plotlyOutput("QC_estimation"), type=5),
						tags$br(), tags$br(), tags$br(), tags$br()
					)
				)),

		#-----------------------------------------------
		# Quantification
		#-----------------------------------------------
				tabPanel('Quantification', value = "quant", tags$div(class="tabs",
					tags$br(), tags$br(),
					fluidRow(column(4,
						conditionalPanel(condition = "!input.externalQuant",
							fluidRow(
								column(9,
									selectInput("quantprofile", "Quantification profile", choices = NULL, width = "100%")),
								column(3, style = "margin-top: 28px;",
									bsButton("viewQuantBtn", label = "View", style="info", disabled = FALSE))
							)
						),
						conditionalPanel(condition = "input.externalQuant",
							fluidRow(
								column(9,
									fileInput(inputId = "externQuantFile", label = "Quantification profile", placeholder = "No selected profile", 
										width = "100%", accept = c( '.tsv', '.txt', '.xlsx' ))
								),
								column(3, style = "margin-top: 28px;",
									bsButton("viewQuantBtn", label = "View", style="info", disabled = FALSE)
								)
							)
						),
						checkboxInput("externalQuant", "External profile", value = FALSE)
					),
					column(8,
						div(
							selectInput(inputId = "listcmpds2", label = "(Un)Select Compounds", width="100%",
								choices = c(), selected = NULL, multiple = TRUE),
							bsButton("quantInvBtn", label = "Invert selection", style="info", disabled = FALSE)
						)
					)),
					column(12, tags$br(), tags$br()),
					column(12,
						div(
							selectInput( inputId = "listsamples2", width="100%", label   = "(Un)Select Samples",
								choices = c(), selected = NULL, multiple = TRUE)
						),
						div( style="margin-top: -15px;", fluidRow(
							column(2, textInput("quantpattern", label = "", value = "", placeholder="Regexp pattern for sample selection")),
							column(3, div( class="selsample", verbatimTextOutput("selquant")))
						))
					),
					column(12,
						tags$br(), tags$br(),
						fluidRow(
							conditionalPanel(condition="output.running==0 && output.endQuant==0",
								bsButton("quantButton", label = "Launch Quantification", style="info", icon = icon("rocket"))
							),
							conditionalPanel(condition="output.running==0 && output.endQuant==1",
								bsButton("quantButton", label = "Launch Quantification", style="info", icon = icon("rocket")),
								downloadButton("exportWBquant", "Export Workbook", class="expbtn"),
								tags$div( id="waitbox3", class="waitbox", style="display: none;"),
								bsButton("quantReset", label = "Reset", style="info", disabled = TRUE)
							),
							conditionalPanel(condition="output.running==1",
								bsButton("quantButton", label = "Launch Quantification", style="info", icon = icon("rocket")),
								bsButton("quantStop", label = "Stop", style="danger", icon = icon("circle-stop"))
							)
						),
						conditionalPanel(condition="output.quantstop==1",
							checkboxInput("quantreset", "Reset", TRUE)
						)
					),
					column(12, tags$br(), bsAlert("AlertQuant")),
					column(12,
						tags$br(),
						conditionalPanel(condition="output.running==1", tags$div(id="progressbar2",
							HTML('<table border=0 CELLPADDING=0 CELLSPACING=0>
								<tr><td colspan=2 style="font-weight:bold;"><span id="pbtitle2"></span></td></tr>
								<tr><td id="pbleft2" style="background-color: #337ab7; width: 0px; height: 10px;"></td>
									<td id="pbright2" style="background-color: #dedede; width: 700px; height: 10px;"></td>
									<td style="font-size:10pt;text-decoration:none;font-weight:bold;">&nbsp;<span id="pbval2">0</span>%</td>
								</tr></table>')
						)),
						verbatimTextOutput("outQuant"),
						verbatimTextOutput("outQuant2"),
						tags$br(), tags$br(), tags$br(), tags$br()
					)
				)),

		#-----------------------------------------------
		# Spectra Viewer
		#-----------------------------------------------
				tabPanel('Spectra viewer', value = "viewer", tags$div(class="tabs",
					tags$br(),
					fluidRow(
						column(11,
							DTOutput("sampleInfos"),
						),
						column(1,
							tags$br(), tags$br(),
							bsButton("logButton2", label = "Log", style="info", disabled = FALSE)
						)
					),
					tags$br(), tags$br(),
					fluidRow(
						column(2,
							selectInput( inputId = "selsamples", label   = "Select a sample", width="100%",
								choices = c(), selected = NULL, multiple = FALSE, selectize=FALSE, size=30),
								tags$br(), tags$br(),
								downloadButton("exportRData", "Export RData", class="expbtn"),
								actionLink("help", label = NULL, icon = icon("info-circle", class = "helpIcon")),
								tags$div( id="waitbox4", class="waitbox", style="display: none;"),
								tags$br(), tags$br(), tags$br(), tags$br()
						),
						column(7, style="width: 58%;",
							tags$div(
								tags$span( id = "toggle_icon", HTML("&#9658;"),
									onclick = "toggleOptionsPanel()",
									style = "cursor: pointer; font-size: 15px;"
								),
								tags$span("Settings", style = "cursor: pointer; font-weight: bold; font-size: 13px;",
									onclick = "toggleOptionsPanel()"),
									style = "margin-bottom: 5px;"
							),
							tags$div( id = "options_panel", style = "display: none;",
								fluidRow(
									column(2,
										radioButtons("tags", "Tags:", TAGS_LIST, inline = FALSE)
									),
									column(2,
										radioButtons("showlegend", "Legend:", c("None" = "none", "Top" = "top", "Bottom" = "bottom"),
											selected='top', inline = FALSE)
									),
									column(3,
										checkboxInput("showgrid", "Show gridlines", TRUE),
										checkboxInput("axislbl", "Show axis labels", FALSE),
										checkboxInput("yaxis", "Show Y axis", TRUE),
										checkboxInput("showpeaklist", "Show peaklist", FALSE)
									),
									column(4,
										checkboxInput("showprofile", "Show profile", FALSE),
										checkboxInput("residus", "Plot with residus", FALSE),
										checkboxInput("baseline", "Plot with baseline", FALSE),
										checkboxInput("specbl", "Spectrum with BL correction", T)
									)
								)
							),
							column(12,
								withSpinner(plotlyOutput("spectrum"), type=7),
								conditionalPanel(condition="output.infopeaks==1",
									verbatimTextOutput("outInfos"),
									tags$br()
								),
								conditionalPanel(condition="output.infoprofile==1",
									DTOutput("outProfile"),
									tags$br()
								),
								conditionalPanel(condition="input.showpeaklist==1",
									fluidRow(
										column(6,
											checkboxInput("cmpdpeaks", "Only the peaks of compounds", TRUE)
										),
										column(6,
											numericInput(inputId = "snr", label = "SNR Threshold", value = 4)
										)
									),
									DTOutput("samplePeaks"),
									tags$br(),
									verbatimTextOutput("peak_row_sel"),
									tags$br(), tags$br(), tags$br(), tags$br()
								)
							)
						),
						column(2,
							selectInput(inputId = "selcmpds", label = "Select a compound", width="100%",
								choices = c(), selected = NULL, multiple = FALSE, selectize=FALSE, size=30)
						)
					)
				)),

		#-----------------------------------------------
		# Help
		#-----------------------------------------------
				tabPanel("Help", tags$div(class="tabs",
					div(class = "markdown-body", includeMarkdown("www/help.md"))
				))

			))
		))
	)),

	# Footer
	tags$div(class="footer-app", HTML(paste0('<div><span style="font-size:11px;">Version ',VERSION,' - ',CPRGHT,' - </span>
		<a href="https://www.bibs.inrae.fr/" target="_blank"><img style="vertical-align:middle;height:10px; width:28px;" src="images/INRAE_logo.png"/></a></div>'))
	)
)
