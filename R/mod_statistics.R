statistics_ui <- function(id) {
 ns <- shiny::NS(id)
 shiny::div(class='guided-workspace',shiny::h2('Compare treatments within a study'),
  shiny::p('For multi-study graphs, use Compare Datasets. Statistical tests here use one independent study, one endpoint and one experimental stratum.'),
  shiny::sidebarLayout(shiny::sidebarPanel(width=4,
   shiny::div(class='workflow-card',shiny::h3('1. Choose the study and measurements'),
    shiny::selectInput(ns('dataset'),'Study',choices=character()),shiny::selectInput(ns('endpoint'),'Endpoint',choices=character()),shiny::uiOutput(ns('strata'))),
   shiny::div(class='workflow-card',shiny::h3('2. Check the treatments to compare'),
    shiny::helpText('Tick two or more groups below. No Ctrl / Cmd key is needed. A t-test requires exactly two.'),
    shiny::checkboxGroupInput(ns('groups'),'Available treatments',choices=character()),
    shiny::actionButton(ns('all_groups'),'Select all treatments'),shiny::actionButton(ns('no_groups'),'Clear treatments')),
   shiny::div(class='workflow-card',shiny::h3('3. Choose a method'),
    shiny::selectInput(ns('method'),'Statistical method',stat_methods),shiny::uiOutput(ns('method_help')),
    shiny::conditionalPanel(paste0("input['",ns('method'),"'] == 'One-way ANOVA'"),
     shiny::selectInput(ns('posthoc'),'Post-hoc comparisons',c('None','Tukey','Dunnett')),
     shiny::checkboxInput(ns('posthoc_gate'),'Only run post-hoc if omnibus p < alpha',TRUE),
     shiny::helpText('Tukey: all pairs. Dunnett: treatments vs control. Disable the gate only for explicitly planned comparisons; adjusted p-values are retained.')),
    shiny::conditionalPanel(paste0("input['",ns('method'),"'] == 'Dunnett' || (input['",ns('method'),"'] == 'One-way ANOVA' && input['",ns('posthoc'),"'] == 'Dunnett')"),shiny::selectInput(ns('control'),'Control treatment',choices=character())),
    shiny::tags$details(shiny::tags$summary('Significance and multiple comparisons'),shiny::numericInput(ns('alpha'),'Significance threshold (alpha)',.05,min=.001,max=.5),
     shiny::conditionalPanel(paste0("input['",ns('method'),"'] == 'Dunn'"),shiny::selectInput(ns('adjust'),'Dunn p-value adjustment',stats::p.adjust.methods,selected='holm'))),
    shiny::tags$details(open=TRUE,shiny::tags$summary('Experimental unit — required before inference'),
     shiny::selectInput(ns('design'),'What do the rows / summary n represent?',c('Independent biological units'='independent','Technical replicates / multiple wells per biological unit'='technical','Paired, repeated or clustered observations'='dependent')),
     shiny::textInput(ns('unit_description'),'Independent unit (e.g. donor, independent culture preparation)'),
     shiny::helpText('Different wells from one donor or culture are not automatically independent biological replicates. For summaries, n must count independent units. Design cannot be inferred from numerical values.'),
     shiny::tags$details(shiny::tags$summary('Selected rows: original order for optional unit IDs'),DT::DTOutput(ns('selected_rows'))),
     shiny::textAreaInput(ns('unit_ids'),'Optional unit IDs: one per selected raw row, in original row order',rows=3),
     shiny::checkboxInput(ns('unit_confirmed'),'I verified independence and that n counts experimental units',FALSE)),
    shiny::actionButton(ns('run'),'Run comparison',class='btn-primary'))),
   shiny::mainPanel(width=8,shiny::uiOutput(ns('origin')),shiny::uiOutput(ns('selection_status')),
    shiny::div(class='workflow-card',shiny::h3('Your selected treatments'),DT::DTOutput(ns('descriptive'))),
    shiny::div(class='workflow-card',shiny::h3('Last executed analysis'),shiny::helpText('Changing the selection does not rerun inference. Run comparison to update these results.'),shiny::h4('Omnibus ANOVA'),DT::DTOutput(ns('omnibus')),shiny::h4('Comparison results'),shiny::verbatimTextOutput(ns('message')),shiny::checkboxInput(ns('result_details'),'Show all result details',FALSE),DT::DTOutput(ns('result'))),
    shiny::div(class='workflow-card',shiny::h3('Design and test guidance'),shiny::verbatimTextOutput(ns('guidance'))),
    shiny::tags$details(shiny::tags$summary('Raw-data diagnostics and assumptions'),shiny::plotOutput(ns('qq'),height='280px'),shiny::verbatimTextOutput(ns('diagnostics'))))))
}
statistics_server <- function(id,state) shiny::moduleServer(id,function(input,output,session) {
 pending_restore <- shiny::reactiveVal(NULL)
 message <- shiny::reactiveVal('Select groups explicitly, then run a method. Supplied summary statistics are never expanded into individuals.')
 shiny::observe({p <- state$project;shiny::updateSelectInput(session,'dataset',choices=stats::setNames(names(p$datasets),vapply(p$datasets,function(x) paste(x$name,x$id),character(1))),selected=if(length(input$dataset) && input$dataset %in% names(p$datasets)) input$dataset else names(p$datasets)[1])})
 shiny::observeEvent(list(input$dataset,state$project$data),{
  d <- state$project$data;shiny::updateSelectInput(session,'endpoint',choices=unique(d$endpoint[d$dataset_id==input$dataset]))
 })
 base <- shiny::reactive({d <- state$project$data;d[d$dataset_id==input$dataset & d$endpoint==input$endpoint,,drop=FALSE]})
 output$strata <- shiny::renderUI({
  d <- base();shiny::tagList(lapply(factors,function(nm) {
   choices <- unique(d[[nm]]);fixed <- length(choices)<=1
   shiny::div(style=if(fixed) 'display:none' else NULL,shiny::selectInput(session$ns(nm),tools::toTitleCase(gsub('_',' ',nm)),choices,selected=shiny::isolate(if(identical(state$stats_settings$dataset,input$dataset)) state$stats_settings$strata[[nm]] %||% input[[nm]] else input[[nm]])))
  }),shiny::helpText('Only factors with a choice of levels are shown. Fixed factors remain part of the study identity.'))
 })
 shiny::outputOptions(output,'strata',suspendWhenHidden=FALSE)
 scoped <- shiny::reactive({d <- base();for(nm in factors) {shiny::req(input[[nm]]);d <- d[d[[nm]]==input[[nm]],,drop=FALSE]}; d})
 restore_ready <- function(s) !is.null(s) && identical(input$dataset,s$dataset) && identical(input$endpoint,s$endpoint) &&
   all(vapply(factors,function(nm) is.null(s$strata[[nm]]) || identical(input[[nm]],s$strata[[nm]]),logical(1)))
 shiny::observeEvent(list(scoped(),pending_restore()),{
  d <- scoped();choices <- unique(d$treatment);s <- pending_restore()
  selected <- if(restore_ready(s)) intersect(unlist(s$groups),choices) else intersect(input$groups,choices)
  shiny::updateCheckboxGroupInput(session,'groups',choices=treatment_choices(d),selected=selected)
  control <- if(restore_ready(s)) s$control else input$control
  shiny::updateSelectInput(session,'control',choices=choices,selected=if(length(control) && control %in% choices) control else if('Control' %in% choices) 'Control' else choices[1])
 })
 shiny::observeEvent(list(input$groups,input$control),{
  s <- pending_restore()
  if(restore_ready(s) && setequal(input$groups,unlist(s$groups)) && identical(input$control,s$control)) pending_restore(NULL)
 },ignoreNULL=FALSE)
 shiny::observeEvent(input$all_groups,shiny::updateCheckboxGroupInput(session,'groups',selected=unique(scoped()$treatment)))
 shiny::observeEvent(input$no_groups,shiny::updateCheckboxGroupInput(session,'groups',selected=character()))
 output$origin <- shiny::renderUI({shiny::req(input$dataset);source_card(state$project$datasets[[input$dataset]],base())})
 output$selection_status <- shiny::renderUI({
  d <- scoped();groups <- intersect(input$groups,unique(d$treatment))
  ready <- statistics_ready()
  shiny::div(class=if(!length(groups)) 'empty-guide' else if(!ready) 'alert alert-warning' else 'source-card',
   if(!length(groups)) 'Choose treatments in step 2. Their sample sizes and summaries will appear here before you run a test.' else if(!ready) 'Statistics unavailable: at least one summary group is missing SD or n. Graphs remain available in Compare Datasets.' else paste(length(groups),'treatments selected ·',nrow(d[d$treatment %in% groups,,drop=FALSE]),'stored rows'),
   shiny::div(paste(vapply(factors[vapply(d[factors],function(x) any(x!='Unspecified'),logical(1))],function(nm) paste(tools::toTitleCase(gsub('_',' ',nm)),paste(unique(d[[nm]]),collapse=', '),sep=': '),character(1)),collapse=' · ')))
 })
 output$method_help <- shiny::renderUI({shiny::helpText(stat_assumptions(input$method))})
 selected <- shiny::reactive({d <- scoped();d[d$treatment %in% input$groups,,drop=FALSE]})
 statistics_ready <- shiny::reactive({d <- selected(); if(!nrow(d)) return(FALSE); summary <- d$mode=='summary'; !any(summary) || all(is.finite(d$n[summary]) & d$n[summary]>=2 & is.finite(d$sd[summary]) & d$sd[summary]>=0)})
 shiny::observeEvent(input$run,{
  tryCatch({
   if(!length(input$groups)) fail('Explicitly select the experimental groups to analyze.')
   settings <- list(dataset=input$dataset,endpoint=input$endpoint,groups=input$groups,control=input$control,method=input$method,alpha=input$alpha,adjust=input$adjust,strata=stats::setNames(lapply(factors,function(nm) input[[nm]]),factors))
   settings$posthoc <- if(input$method=='One-way ANOVA') input$posthoc %||% 'None' else 'None'
   settings$posthoc_gate <- isTRUE(input$posthoc_gate);settings$design <- input$design;settings$unit_confirmed <- isTRUE(input$unit_confirmed);settings$unit_description <- input$unit_description
   settings$unit_ids <- if(nzchar(trimws(input$unit_ids %||% ''))) strsplit(trimws(input$unit_ids),'\n')[[1]] else character()
   fit <- run_analysis_plan(selected(),settings);res <- fit$results
   p <- state$project;p$omnibus_results <- fit$omnibus;p$results <- res;p$analysis_context <- analysis_context(selected(),settings,res);state$project <- p;state$stats_settings <- settings
   message(paste('Completed:',input$method,if(settings$posthoc!='None') paste('+',settings$posthoc),fit$note,'·',stat_assumptions(input$method)))
  },error=function(e) {message(conditionMessage(e));shiny::showNotification(conditionMessage(e),type='error',duration=10)})
 })
 shiny::observeEvent(list(input$dataset,input$endpoint,input$groups,input$design,input$unit_description,input$unit_ids,lapply(factors,function(nm) input[[nm]])),shiny::updateCheckboxInput(session,'unit_confirmed',value=FALSE),ignoreInit=TRUE)
 output$selected_rows <- DT::renderDT({d <- selected();shiny::validate(shiny::need(nrow(d)>0,'Select groups first.'));DT::datatable(data.frame(Row=seq_len(nrow(d)),d[c('treatment','dose','mode','value','mean','n')]),rownames=FALSE,options=list(scrollX=TRUE))})
 output$omnibus <- DT::renderDT({d <- state$project$omnibus_results;shiny::validate(shiny::need(!is.null(d) && nrow(d)>0,'Run one-way ANOVA to retain an omnibus table here.'));DT::formatSignif(DT::datatable(d[intersect(c('method','statistic','df','residual_df','p','alpha','sample_sizes'),names(d))],rownames=FALSE,options=list(scrollX=TRUE)),columns=intersect(c('statistic','df','residual_df','p','alpha'),names(d)),digits=6)})
 output$guidance <- shiny::renderText(if(statistics_ready()) diagnostic_guidance(selected()) else 'Statistical analyses are unavailable because one or more summary groups lack SD and/or n. Graphs remain available in Compare Datasets.')
 output$message <- shiny::renderText(message())
 output$result <- DT::renderDT({
  d <- state$project$results
  primary <- intersect(c('comparison','p','estimate','lower','upper','df','correction','sample_sizes','confidence'),names(d))
  shown <- if(isTRUE(input$result_details)) names(d) else primary
  tab <- DT::datatable(d[shown],class='compact nowrap',rownames=FALSE,options=list(scrollX=TRUE))
  numeric <- shown[vapply(d[shown],is.numeric,logical(1))];if(length(numeric)) tab <- DT::formatSignif(tab,columns=numeric,digits=6)
  tab
 })
 output$descriptive <- DT::renderDT({d <- selected();shiny::validate(shiny::need(nrow(d)>0,'Tick treatment checkboxes in step 2 to preview their summaries.'),shiny::need(statistics_ready(),'Statistics are unavailable because summary data require SD and n. Graphs remain available.'));summary <- summarise_groups(d,1-input$alpha);cols <- c('treatment','dose','mean','sd','n','se','lower','upper');tab <- DT::datatable(summary[cols],rownames=FALSE,colnames=c('Treatment','Dose','Mean','SD','n','SEM','CI lower','CI upper'),options=list(scrollX=TRUE));DT::formatSignif(tab,columns=c('mean','sd','se','lower','upper'),digits=6)})
 residuals <- shiny::reactive({d <- selected();shiny::req(nrow(d),all(d$mode=='raw'));d$value-ave(d$value,d$treatment,FUN=mean)})
 output$qq <- shiny::renderPlot({r <- residuals();shiny::req(length(r)>2);stats::qqnorm(r,main='Q–Q plot of within-group residuals');stats::qqline(r,col='#0072B2')})
 output$diagnostics <- shiny::renderPrint({r <- residuals(); if(length(r)>=3 && length(r)<=5000 && stats::sd(r)>0) print(stats::shapiro.test(r));cat('\nResidual normality is descriptive; independence comes from the experimental design.\n');d <- selected();if(length(unique(d$treatment))>1) print(stats::fligner.test(value~treatment,data=d))})
 shiny::observeEvent(state$restore,{
  shiny::updateCheckboxInput(session,'unit_confirmed',value=FALSE)
  message('Stored results describe the last executed analysis. Reconfirm units and run a comparison to update inference.')
  s <- state$stats_settings;if(!length(s)) {shiny::updateSelectInput(session,'posthoc',selected='None');shiny::updateSelectInput(session,'design',selected='independent');shiny::updateTextInput(session,'unit_description',value='');pending_restore(NULL);return()};pending_restore(s)
  shiny::updateSelectInput(session,'posthoc',selected=s$posthoc %||% 'None');shiny::updateSelectInput(session,'design',selected=s$design %||% 'independent')
  for(nm in intersect(names(s),c('dataset','endpoint','control','method','adjust','posthoc','design'))) shiny::updateSelectInput(session,nm,selected=s[[nm]])
  shiny::updateTextInput(session,'unit_description',value=s$unit_description %||% '');shiny::updateTextAreaInput(session,'unit_ids',value=paste(unlist(s$unit_ids),collapse='\n'));shiny::updateCheckboxInput(session,'unit_confirmed',value=FALSE);shiny::updateCheckboxInput(session,'posthoc_gate',value=s$posthoc_gate %||% TRUE)
  shiny::updateNumericInput(session,'alpha',value=s$alpha);shiny::updateCheckboxGroupInput(session,'groups',selected=unlist(s$groups))
 },ignoreInit=TRUE)
})
