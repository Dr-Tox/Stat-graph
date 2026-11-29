plan_fixture <- function() list(method='One-way ANOVA',posthoc='Tukey',posthoc_gate=FALSE,design='independent',unit_confirmed=TRUE,unit_description='independent animal',unit_ids=character(),alpha=.05,adjust='holm',control='Control')
plan_data <- function() {p <- example_project(4);d <- p$data;d[d$dataset_id=='study_4' & d$sex=='Male',]}
testthat::test_that('ANOVA plus post-hoc retains exact reference results and family corrections', {
 d <- plan_data();s <- plan_fixture();fit <- run_analysis_plan(d,s)
 testthat::expect_equal(fit$omnibus,run_analysis(d,'One-way ANOVA'))
 testthat::expect_equal(fit$results,run_analysis(d,'Tukey'))
 s$posthoc <- 'Dunnett';testthat::expect_equal(run_analysis_plan(d,s)$results,run_analysis(d,'Dunnett',control='Control'))
 p <- example_project();p$results <- fit$results;p$omnibus_results <- fit$omnibus
 testthat::expect_equal(nrow(report_results(p)),7L)
 f <- tempfile();save_project(p,f);q <- load_project(f);testthat::expect_equal(report_results(q),report_results(p))
 d$value <- rep(seq(-1,1,length.out=8),4);s$posthoc_gate <- TRUE;fit <- run_analysis_plan(d,s)
 testthat::expect_match(fit$note,'skipped');testthat::expect_equal(fit$results,fit$omnibus)
})
testthat::test_that('unit safeguards block declared dependence, unconfirmed designs and duplicate IDs', {
 d <- plan_data();s <- plan_fixture()
 for(design in c('technical','dependent')) {s$design <- design;testthat::expect_error(run_analysis_plan(d,s),'not supported')}
 s <- plan_fixture();s$unit_confirmed <- FALSE;testthat::expect_error(run_analysis_plan(d,s),'confirm')
 s <- plan_fixture();s$unit_ids <- rep('donor1',nrow(d));testthat::expect_error(run_analysis_plan(d,s),'Repeated unit IDs')
 s$unit_ids <- as.character(seq_len(nrow(d)));testthat::expect_silent(run_analysis_plan(d,s))
 s$unit_ids <- 'one';testthat::expect_error(run_analysis_plan(d,s),'one nonempty ID')
 testthat::expect_match(diagnostic_guidance(d),'not select a test solely')
})
testthat::test_that('reproducibility zip executes standalone with matching numerical results', {
 p <- example_project(4);d <- plan_data();s <- plan_fixture();s$dataset <- 'study_4';s$endpoint <- 'Relative liver weight';s$groups <- unique(d$treatment);s$strata <- as.list(d[1,factors])
 fit <- run_analysis_plan(d,s);p$results <- fit$results;p$omnibus_results <- fit$omnibus
 p$settings <- list(statistics=s,axes=axis_settings(),graph=graph_defaults(),view=list(endpoint=s$endpoint,filters=list()))
 path <- tempfile(fileext='.zip');export_reproducibility_bundle(p,path,source_root=root);folder <- tempfile();dir.create(folder);utils::unzip(path,exdir=folder)
 old <- setwd(folder);on.exit(setwd(old));testthat::expect_silent(source('run_analysis.R'))
 got <- utils::read.csv('statistics.csv');testthat::expect_equal(got$p,report_results(p)$p,tolerance=1e-12)
 testthat::expect_true(file.info('figure.pdf')$size>1000)
})
testthat::test_that('summary plans use sufficient statistics and planned post-hoc is explicit', {
 d <- plan_data();s <- plan_fixture();sm <- summarise_groups(d);sm$mode <- 'summary';sm$value <- NA_real_
 testthat::expect_equal(run_analysis_plan(sm,s)$results,run_analysis_plan(d,s)$results)
 testthat::expect_equal(run_analysis_plan(sm,s)$omnibus,run_analysis_plan(d,s)$omnibus)
 s$unit_ids <- as.character(seq_len(nrow(sm)));testthat::expect_error(run_analysis_plan(sm,s),'selected raw row')
 s <- plan_fixture();d$value <- rep(seq(-1,1,length.out=8),4);fit <- run_analysis_plan(d,s)
 testthat::expect_equal(fit$results,run_analysis(d,'Tukey'))
 p <- new_project();p$results <- fit$omnibus;p$omnibus_results <- fit$omnibus;testthat::expect_equal(nrow(report_results(p)),1L)
})

testthat::test_that('sampling-error figures explicitly disclose the independence assumption', {
 p <- example_project(1);d <- comparison_data(p,p$selected,'Relative liver weight');g <- graph_defaults();g$type <- 'Mean ± SEM'
 fig <- build_figure(d,g=g);testthat::expect_true(any(grepl('Aggregate technical replicates',fig$notes)))
})
