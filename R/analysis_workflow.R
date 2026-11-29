validate_experimental_units <- function(d,design,confirmed,description,ids=character()) {
 if(!identical(design,'independent')) fail('This design is not supported by independent-group tests. Aggregate technical replicates to one prespecified value per independent biological unit, or use an appropriate paired/clustered/mixed model outside StatLab. Do not count wells or readings from the same biological unit as independent n.')
 if(!isTRUE(confirmed) || !nzchar(trimws(description))) fail('Describe the independent experimental unit and confirm that rows (or summary n) represent independent units before inference.')
 if(length(ids)) {
  if(any(d$mode!='raw') || length(ids)!=nrow(d) || anyNA(ids) || any(!nzchar(trimws(ids)))) fail('Optional unit IDs require one nonempty ID per selected raw row, in preview order.')
  if(anyDuplicated(trimws(ids))) fail('Repeated unit IDs detected. Technical replicates and repeated/paired observations cannot be analyzed as independent rows.')
 }
 invisible(TRUE)
}
run_analysis_plan <- function(d,settings) {
 validate_experimental_units(d,settings$design,settings$unit_confirmed,settings$unit_description,unlist(settings$unit_ids))
 method <- settings$method;posthoc <- settings$posthoc %||% 'None'
 if(!posthoc %in% c('None','Tukey','Dunnett')) fail('Unsupported post-hoc method.')
 if(method!='One-way ANOVA' && posthoc!='None') fail('Combined post-hoc comparisons require one-way ANOVA.')
 first <- run_analysis(d,method,control=settings$control,alpha=settings$alpha,adjust=settings$adjust)
 omnibus <- if(method=='One-way ANOVA') first else data.frame()
 result <- first;note <- ''
 if(method=='One-way ANOVA' && posthoc!='None') {
  if(isTRUE(settings$posthoc_gate) && first$p>=settings$alpha) note <- 'Post-hoc skipped: omnibus p is not below alpha and the significance gate is enabled.'
  else result <- run_analysis(d,posthoc,control=settings$control,alpha=settings$alpha,adjust=settings$adjust)
 }
 list(results=result,omnibus=omnibus,note=note)
}
report_results <- function(p) {
 pair <- p$results;overall <- p$omnibus_results
 if(is.null(overall) || !nrow(overall) || identical(pair,overall)) return(pair)
 dplyr::bind_rows(transform(overall,stage='Omnibus'),transform(pair,stage='Post-hoc'))
}
diagnostic_guidance <- function(d) {
 if(!nrow(d)) return('Select treatments to see design and assumption guidance.')
 n <- length(unique(d$treatment));summary <- any(d$mode!='raw');checks <- character()
 if(!summary) {
  residual <- d$value-ave(d$value,d$treatment,FUN=mean)
  if(length(residual)>=3 && length(residual)<=5000 && stats::sd(residual)>0) {
   p <- stats::shapiro.test(residual)$p.value
   checks <- c(checks,paste('Residual Shapiro p =',format(p,digits=4),if(p<.05) '(exploratory flag at 0.05): inspect Q–Q departures and outliers; do not switch tests automatically.' else ': a nonsignificant value does not establish normality.'))
  }
  if(n>1) {
   p <- tryCatch(suppressWarnings(stats::fligner.test(value~treatment,data=d)$p.value),error=function(e) NA_real_)
   if(is.finite(p)) checks <- c(checks,paste('Fligner spread p =',format(p,digits=4),if(p<.05) '(exploratory flag at 0.05): equal-variance assumptions need review.' else ': inspect group spreads and sample sizes despite the nonsignificant screen.'))
  }
 }
 paste(c(checks,'Start with the experimental design: diagnostics cannot establish independence or detect all pseudoreplication.',
  if(summary) 'Summary inputs cannot support residual Q–Q, Shapiro or rank tests. Check raw-data assumptions independently; n must count biological units.' else 'Inspect residual Q–Q patterns, group sizes, spread and outliers together. Small samples make normality tests weak; large samples detect minor deviations.',
  if(n==2) 'For two independent groups, Welch allows unequal variances; Student assumes equal variances.' else 'For multiple independent groups, classical ANOVA/Tukey/Dunnett require plausible equal error variances. Material heteroscedasticity needs an appropriate alternative outside the current multi-group engine.',
  'Rank methods require raw data and address distributions/ranks, not automatically differences in means. Do not select a test solely from a Shapiro p-value.',
  'Diagnostics refer to the current selection. Results remain the last explicitly executed analysis until Run comparison is clicked.'),collapse='\n\n')
}
export_reproducibility_bundle <- function(p,path,source_root='.') {
 path <- normalizePath(path,mustWork=FALSE)
 folder <- tempfile('statlab_repro_');dir.create(folder);on.exit(unlink(folder,recursive=TRUE),add=TRUE)
 dir.create(file.path(folder,'R'));files <- list.files(file.path(source_root,'R'),full.names=TRUE,pattern='\\.R$');file.copy(files,file.path(folder,'R'))
 save_project(p,file.path(folder,'project.json'))
 writeLines(c('# Run from this extracted folder. Install the same dependencies recorded in renv.lock.',
  'for (f in list.files("R", full.names=TRUE, pattern="\\\\.R$")) source(f)',
  'p <- load_project("project.json")',
  'a <- normalize_settings(p$settings$axes, axis_settings()); g <- normalize_settings(p$settings$graph, graph_defaults())',
  'd <- comparison_data(p, setdiff(p$selected, unlist(p$settings$view$hidden)), unlist(p$settings$view$endpoint), lapply(p$settings$view$filters, unlist))',
  'fig <- build_figure(d, a, g)',
  'export_figure(fig, "figure.pdf", "pdf", g$export_width, g$export_height, g$export_dpi)',
  's <- p$settings$statistics',
  'if (length(s) && nrow(p$results)) {',
  '  if (is.null(s$unit_confirmed)) stop("Legacy analysis: confirm experimental units in StatLab and rerun before reproducing inference.")',
  '  x <- p$data[p$data$dataset_id==s$dataset & p$data$endpoint==s$endpoint & p$data$treatment %in% unlist(s$groups), , drop=FALSE]',
  '  for (nm in factors) x <- x[x[[nm]]==s$strata[[nm]], , drop=FALSE]',
  '  fit <- run_analysis_plan(x,s); p$results <- fit$results; p$omnibus_results <- fit$omnibus',
  '  write.csv(report_results(p), "statistics.csv", row.names=FALSE)',
  '}'),file.path(folder,'run_analysis.R'))
 file.copy(file.path(source_root,'renv.lock'),folder)
 writeLines(c('StatLab reproducibility bundle','Extract, set the working directory to this folder and run Rscript run_analysis.R.',
  'Restore renv.lock first in an isolated library if required. No installation or remote calls occur automatically.',
  'Contains scientific data and the exact local R sources. Imported JSON is never evaluated as code.',
  'Figures reproduce current comparison settings; inference reproduces the last explicitly executed selection.'),file.path(folder,'README.txt'))
 zip::zipr(path,files=c('R','project.json','run_analysis.R','renv.lock','README.txt'),root=folder)
}
