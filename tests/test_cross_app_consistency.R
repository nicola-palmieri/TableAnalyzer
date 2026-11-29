library(testthat)
library(shiny)
library(DT)
for (file in list.files('../R', pattern = '[.]R$', full.names = TRUE)) source(file)

test_that('only complete permutations commit orders and data changes reconcile levels', {
  data <- reactiveVal(data.frame(group = factor(c('Control','A','B'), levels = c('Control','A','B'))))
  fixture <- function(id) moduleServer(id, function(input, output, session) {
    table_level_orders(input, data, reactive(list(order = 'group')))
  })
  testServer(fixture, {
    order <- session$returned
    session$flushReact()
    expect_identical(order()$group, c('Control','A','B'))
    session$setInputs(order = c('A','B'))
    expect_identical(order()$group, c('Control','A','B'))
    session$setInputs(order = c('B','Control','A'))
    expect_identical(order()$group, c('B','Control','A'))
    session$setInputs(order = c('A','A','B'))
    expect_identical(order()$group, c('B','Control','A'))
    session$setInputs(order = c('missing','A','B'))
    expect_identical(order()$group, c('B','Control','A'))
    data(data.frame(group = factor(c('Control','B'), levels = c('Control','B')))); session$flushReact()
    expect_identical(order()$group, c('B','Control'))
    data(data.frame(group = factor(c('Control','A','B'), levels = c('Control','A','B')))); session$flushReact()
    expect_identical(order()$group, c('B','Control','A'))
  })
})

test_that('rebuilding order widgets retains each variable order and reference', {
  d <- data.frame(a=factor(c('C','A','B')),b=factor(c('C','A','B')))
  variable <- reactiveVal('a')
  fixture <- function(id) moduleServer(id,function(input,output,session) {
    table_level_orders(input,reactive(d),reactive(list(order=variable())))
  })
  testServer(fixture,{
    session$setInputs(order=c('B','C','A'))
    expect_identical(session$returned()$a,c('B','C','A'))
    variable('b');session$flushReact()
    expect_identical(session$returned()$b,c('A','B','C'))
    session$setInputs(order=c('C','A','B'))
    expect_identical(session$returned()$b,c('C','A','B'))
    variable('a');session$flushReact()
    expect_identical(session$returned()$a,c('B','C','A'))
  })
})

test_that('incomplete ANOVA orders retain all observations and the explicit Dunnett reference', {
  d <- expand.grid(group = factor(c('Control','A','B'), levels=c('Control','A','B')), block=c('x','z'), replicate=1:4)
  d$y <- seq_len(nrow(d)) + sin(seq_len(nrow(d)))
  testServer(one_way_anova_server, args=list(filtered_data=reactive(d)), {
    session$setInputs(group='group', order=c('B','Control','A'), `response-response`='y', run=1)
    expect_identical(models()$orders$order1, c('B','Control','A'))
    session$setInputs(order=c('Control','A'), run=2)
    model <- models()$models[[1]]$model
    expect_equal(nobs(model), nrow(d))
    expect_identical(attr(model,'dunnett_references')[["group"]], 'B')
  })
  testServer(two_way_anova_server, args=list(filtered_data=reactive(d)), {
    session$setInputs(factor1='group',factor2='block',order1=c('Control','A','B'),order2=c('z','x'),`response-response`='y',run=1)
    session$setInputs(order1=c('A','B'),order2='x',run=2)
    model <- models()$models[[1]]$model
    expect_equal(nobs(model),nrow(d))
    expect_identical(models()$orders$order1,c('Control','A','B'))
    expect_identical(models()$orders$order2,c('z','x'))
  })
})

test_that('LM and LMM ordering preserves all model observations and stratification levels', {
  d <- expand.grid(group=factor(c('C','A','B')), subject=factor(1:8))
  d$y <- as.numeric(d$subject)*2 + as.numeric(d$group) + sin(seq_len(nrow(d)))
  for (engine in c('lm','lmm')) testServer(regression_server,
    args=list(data=reactive(d),engine=engine), {
      session$setInputs(dep='y',fixed='group',order_group=c('B','A','C'),random=if(engine=='lmm') 'subject' else character(),run=1)
      session$setInputs(order_group=c('A','C'),run=2)
      expect_equal(nobs(models()$flat_models[[1]]$model), nrow(d))
      expect_identical(levels(model.frame(models()$flat_models[[1]]$model)$group),c('B','A','C'))
    })
  testServer(stratification_server,args=list(data=reactive(d)),{
    session$setInputs(stratify_var='group',strata_order=c('B','A','C'))
    expect_identical(session$returned()$levels,c('B','A','C'))
    session$setInputs(strata_order='A')
    expect_identical(session$returned()$levels,c('B','A','C'))
  })
})

test_that('example actions and format changes cannot reload stale files', {
  withr::local_dir('..')
  path <- normalizePath('data/toy_animal_trial_data_long.xlsx')
  testServer(upload_server,{
    session$setInputs(data_source='long',load_example=1)
    expect_gt(nrow(df()),0)
    session$setInputs(file=data.frame(name='user.xlsx',datapath=path))
    expect_false(is.null(active_file()))
    session$setInputs(load_example=2)
    example <- df()
    expect_null(active_file())
    session$setInputs(sheet='Sheet1',replicate_col='changed')
    expect_identical(df(),example)
    session$setInputs(data_source='wide')
    expect_null(df())
    session$setInputs(sheet='Sheet1')
    expect_null(df())
    session$setInputs(load_example=3)
    expect_identical(df(),example)
  })
})

test_that('dataset metrics use actual types and retained row counts including empty data',{
  d <- data.frame(x=1:3,g=factor(letters[1:3]),flag=c(TRUE,FALSE,TRUE),date=as.Date('2026-01-01')+1:3)
  text <- function(x) xml2::xml_text(xml2::read_html(htmltools::renderTags(x)$html))
  expect_null(table_dataset_metrics(NULL))
  doc <- xml2::read_html(htmltools::renderTags(table_dataset_metrics(d))$html)
  expect_equal(xml2::xml_text(xml2::xml_find_all(doc,'//*[contains(@class,"upload-stat-value")]')),c('3','4','1','2'))
  expect_match(text(table_dataset_metrics(d[0,,drop=FALSE],3)),'0/3',fixed=TRUE)
  testServer(mod_filter_server,args=list(uploaded_data=reactive(d)),{
    session$setInputs(columns='x',min_x=2,max_x=3)
    expect_match(output$metrics$html,'2/3',fixed=TRUE)
  })
})

test_that('model controls are compact and previews remain outside the sidebar',{
  doc <- xml2::read_html(htmltools::renderTags(reg_interactions_ui(NS('lm'),c('a','b','c'),c('a','b','c'),selected='a:b'))$html)
  expect_length(xml2::xml_find_all(doc,'//select[@multiple]'),1)
  expect_length(xml2::xml_find_all(doc,'//option'),3)
  expect_identical(xml2::xml_attr(xml2::xml_find_all(doc,'//option[@selected]'),'value'),'a:b')
  doc <- xml2::read_html(htmltools::renderTags(mod_analyze_ui('analysis'))$html)
  expect_length(xml2::xml_find_all(doc,'//*[contains(@class,"app-sidebar")]//*[@id="analysis-lm-formula_preview"]'),0)
  expect_length(xml2::xml_find_all(doc,'//*[@id="analysis-lm-formula_preview"]'),1)
})

test_that('result browsing does not invalidate a fitted report but model edits do', {
  d <- data.frame(y=1:12+sin(1:12),x=rep(1:4,3))
  testServer(regression_server,args=list(data=reactive(d)),{
    session$setInputs(dep='y',covar='x',run=1)
    expect_true(output$download_ready)
    session$setInputs(results_tabs='second',strata_tabs_1='group',summary_help=1)
    expect_true(output$download_ready)
    session$setInputs(covar=character())
    expect_false(output$download_ready)
  })
})
