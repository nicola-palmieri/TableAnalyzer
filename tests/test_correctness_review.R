library(testthat)
library(shiny)
library(DT)
library(dplyr)
library(ggplot2)
library(officer)
library(flextable)
for (f in list.files('../R', pattern = '[.]R$', full.names = TRUE)) source(f)

review_data <- function() {
  d <- expand.grid(group = factor(c('C', 'B', 'A'), levels = c('C', 'B', 'A')),
    subject = factor(paste0('s', 1:6)), replicate = 1:2)
  d$y <- 2 * as.integer(d$group) + as.integer(d$subject) / 3 + sin(seq_len(nrow(d)))
  d$other <- d$y + cos(seq_len(nrow(d)))
  d$y[d$group == 'C'] <- NA_real_
  d
}
read_report <- function(file) paste(officer::docx_summary(officer::read_docx(file))$text, collapse = '\n')

test_that('response-specific complete cases determine ANOVA and regression Type III contrasts', {
  d <- review_data()
  info <- prepare_stratified_anova(d, c('y', 'other'), 'oneway_anova', 'group', c('C', 'B', 'A'))
  for (resp in c('y', 'other')) {
    fit <- info$models[[resp]]$model
    expect_s3_class(fit, 'lm')
    if (is.null(fit)) next
    used <- droplevels(d[complete.cases(d[, c(resp, 'group')]), ])
    ref <- lm(reformulate('group', resp), used, contrasts = list(group = contr.sum(nlevels(used$group))))
    expect_identical(levels(fit$model$group), levels(used$group))
    expect_equal(unname(as.matrix(car::Anova(fit, type = 3))), unname(as.matrix(car::Anova(ref, type = 3))))
  }
  for (engine in c('lm', 'lmm')) {
    rhs <- c('`group`', if (engine == 'lmm') '(1|`subject`)')
    fit <- tryCatch(suppressMessages(suppressWarnings(reg_fit_model('y', rhs, d, engine))), error = identity)
    expect_false(inherits(fit, 'error'))
    if (inherits(fit, 'error')) next
    expect_identical(levels(model.frame(fit)$group), c('B', 'A'))
    if (engine == 'lm') expect_equal(unname(fit$contrasts$group), unname(contr.sum(2)))
    else expect_equal(unname(attr(lme4::getME(fit, 'X'), 'contrasts')$group), unname(contr.sum(2)))
  }
})

test_that('self-prediction fails only the affected response', {
  d <- data.frame(y = 1:10, other = (1:10)^2)
  expect_error(suppressWarnings(reg_fit_model('y', '`y`', d)), 'response|predictor', ignore.case = TRUE)
  info <- suppressWarnings(fit_all_models(d, c('y', 'other'), '`y`', list(var = NULL), 'lm', TRUE))
  expect_identical(info$success_responses, 'other')
  expect_match(info$fits$y$strata[[1]]$error, 'response|predictor', ignore.case = TRUE)
})

test_that('ANOVA raw plots and summaries exclude response and factor missingness per model', {
  d <- data.frame(group = factor(c('A', 'A', 'B', 'B', NA, 'A')),
    y = c(1, 3, 7, 9, 1000, NA), other = c(NA, 4, 6, 8, 900, 2))
  info <- prepare_stratified_anova(d, c('y', 'other'), 'oneway_anova', 'group', c('A', 'B'))
  for (resp in info$responses) {
    fit_rows <- rownames(model.frame(info$models[[resp]]$model))
    plot <- plot_anova_boxplot(d, info)$plot
    # Each response panel must contain only observations used in its own model.
    panel <- if (inherits(plot, 'patchwork')) plot[[match(resp, info$responses)]] else plot
    expect_setequal(rownames(panel$data), fit_rows)
    stats <- anova_summarise_stats(d, resp, 'group', NULL)
    expect_false(anyNA(stats$group))
    expected <- aggregate(d[[resp]], list(d$group), mean, na.rm = TRUE)
    expect_equal(stats$.ta_mean, expected$x)
  }
})

test_that('invalid responses and strata do not veto valid ANOVA or regression fits', {
  d <- data.frame(group = factor(rep(c('A','B'), each = 6)),
    stratum = c(rep('good', 9), rep('bad', 3)), y = (1:12)^1.3,
    constant = 1, missing = NA_real_)
  testServer(one_way_anova_server, args = list(filtered_data = reactive(d)), {
    session$setInputs(group = 'group', order = c('A','B'), `response-multi_resp` = TRUE,
      `response-response` = c('y','constant','missing'), `strat-stratify_var` = 'stratum',
      `strat-strata_order` = c('good','bad'), run = 1)
    info <- tryCatch(models(), error = identity)
    expect_false(inherits(info, 'error'))
    if (!inherits(info, 'error')) {
      expect_s3_class(info$models$good$y$model, 'lm')
      expect_null(info$models$bad$y$model)
      expect_match(info$models$good$constant$error, 'variance|constant')
    }
  })
  testServer(regression_server, args = list(data = reactive(d), allow_multi_response = TRUE), {
    session$setInputs(fixed = 'group', order_group = c('A','B'),
      `response-multi_resp` = TRUE, `response-response` = c('y','constant','missing'),
      `strat-stratify_var` = 'stratum', `strat-strata_order` = c('good','bad'), run = 1)
    info <- tryCatch(models(), error = identity)
    expect_false(inherits(info, 'error'))
    if (!inherits(info, 'error')) expect_identical(info$success_responses, 'y')
  })
})

test_that('categorical and logical empty selections survive widget rebuilding', {
  d <- data.frame(group = c('A','B'), flag = c(TRUE,FALSE), value = 1:2)
  testServer(mod_filter_server, args = list(uploaded_data = reactive(d)), {
    session$flushReact()
    session$setInputs(columns = c('group','flag'), filter_group = character(), filter_flag = character())
    session$setInputs(columns = c('group','flag','value'))
    document <- xml2::read_html(output$filter_widgets$html)
    expect_length(xml2::xml_find_all(document, '//option[@selected]'), 0)
    expect_length(xml2::xml_find_all(document, '//input[@checked]'), 0)
    expect_equal(nrow(filtered_df()), 0)
    session$setInputs(filter_group = NULL, filter_flag = NULL, columns = c('group','flag'))
    expect_length(filter_state$group$selected, 0)
    expect_length(filter_state$flag$selected, 0)
  })
})

test_that('ambiguous human category labels cannot misassign significance stars', {
  d <- data.frame(group = factor(rep(c('Ref', 'Treatment (1)', 'Treatment 1'), each = 10),
    levels = c('Ref', 'Treatment (1)', 'Treatment 1')), y = c(1:10, 101:110, 1:10))
  info <- prepare_stratified_anova(d, 'y', 'oneway_anova', 'group', levels(d$group))
  out <- prepare_anova_outputs(info$models$y$model, 'group')
  stats <- anova_summarise_stats(d, 'y','group',NULL)
  p <- build_single_factor_barplot(stats, '', 'group','red',12,out$posthoc_table)
  annotations <- ggplot_build(p)$data[[3]]
  expect_equal(nrow(annotations),1)
  expect_equal(as.numeric(annotations$x),2)
})

test_that('partial ANOVA and regression exports explicitly include failed models', {
  d <- data.frame(y = (1:12)^1.2, bad = NA_real_, group = factor(rep(c('A','B'),each=6)))
  info <- prepare_stratified_anova(d, c('y','bad'), 'oneway_anova','group',c('A','B'))
  file <- tempfile(fileext='.docx');on.exit(unlink(file),add=TRUE)
  download_all_anova_results(info,file)
  expect_match(read_report(file),'bad')
  expect_match(read_report(file),'fail|observation|case',ignore.case=TRUE)
  reg <- fit_all_models(d,c('y','bad'),'`group`',list(var=NULL),'lm',TRUE)
  write_lm_docx_combined(reg$flat_models,file)
  expect_match(read_report(file),'bad')
  expect_match(read_report(file),'fail|observation|case',ignore.case=TRUE)
})

test_that('singular mixed fits retain results and report diagnostics in exports', {
  d <- expand.grid(subject = factor(1:8), replicate = 1:4)
  d$x <- d$replicate
  d$y <- 2*d$x + rep(c(-1,1,1,-1),each=8)
  info <- suppressMessages(suppressWarnings(fit_all_models(d,'y',c('`x`','(1|`subject`)'),list(var=NULL),'lmm',FALSE)))
  expect_length(info$flat_models,1)
  expect_true(lme4::isSingular(info$model))
  text <- paste(capture.output(render_model_summary('lmm',info$model)), collapse='\n')
  expect_match(text,'singular',ignore.case=TRUE)
  file <- tempfile(fileext='.docx');on.exit(unlink(file),add=TRUE)
  write_lm_docx_combined(info$flat_models,file)
  expect_match(read_report(file),'singular',ignore.case=TRUE)
})

test_that('two-way and stratified Type III results match complete-case reference fits', {
  d <- review_data()
  d$second <- factor(rep(c('Y','X'), length.out=nrow(d)),levels=c('Y','X'))
  d$stratum <- factor(ifelse(d$replicate==1,'one','two'),levels=c('two','one'))
  d$subject[c(2, 6)] <- NA
  for (stratified in c(FALSE,TRUE)) {
    strat <- if (stratified) list(var='stratum',levels=c('two','one')) else list(var=NULL)
    for (engine in c('lm','lmm')) {
      rhs <- c('`group` * `second`',if(engine=='lmm')'(1|`subject`)')
      info <- fit_all_models(d,c('y','other'),rhs,strat,engine,TRUE)
      for(resp in c('y','other')) for (i in seq_along(info$fits[[resp]]$strata)) {
        entry <- info$fits[[resp]]$strata[[i]]
        expect_null(entry$error)
        if(is.null(entry$model))next
        sub <- if(stratified)d[d$stratum==entry$label,] else d
        vars <- c(resp,'group','second',if(engine=='lmm')'subject')
        used <- droplevels(sub[complete.cases(sub[,vars]),])
        form <- as.formula(reg_formula_text(resp,rhs))
        ref <- suppressMessages(suppressWarnings(if(engine=='lm')
          lm(form,used,contrasts=list(group=contr.sum(nlevels(used$group)),second=contr.sum(2))) else
          lmerTest::lmer(form,used,contrasts=list(group=contr.sum(nlevels(used$group)),second=contr.sum(2)))))
        actual <- if(engine=='lm')car::Anova(entry$model,type=3) else anova(entry$model,type=3)
        expected <- if(engine=='lm')car::Anova(ref,type=3) else anova(ref,type=3)
        expect_equal(as.matrix(actual),as.matrix(expected),tolerance=1e-8)
        expect_identical(rownames(model.frame(entry$model)),rownames(used))
      }
    }
    info <- prepare_stratified_anova(d,c('y','other'),'twoway_anova','group',c('C','B','A'),
      'second',c('Y','X'),stratification=strat)
    entries <- if(stratified)info$models else list(Overall=info$models)
    for(entry in entries)for(resp in names(entry))expect_s3_class(entry[[resp]]$model,'lm')
  }
})

test_that('two-way plots use response-specific model rows for summaries and jitter', {
  d <- data.frame(a=factor(rep(c('A','B'),each=8)),b=factor(rep(c('Y','X'),8)),
    y=(1:16)^1.3,other=(16:1)^1.2)
  d$y[1]<-NA;d$other[4]<-NA;d$b[2]<-NA
  d$other[1]<-10000
  info <- prepare_stratified_anova(d,c('y','other'),'twoway_anova','a',c('B','A'),'b',c('X','Y'))
  context <- initialize_anova_plot_context(d,info,list())
  for(resp in info$responses) {
    used <- anova_observations(context$data,resp,'a','b',context)
    expect_identical(rownames(used),rownames(model.frame(info$models[[resp]]$model)))
    entries <- generate_anova_stats_entries(context,context$data,resp,'a','b',NULL)
    stats <- entries[[1]]$stats_df
    ref <- used |> group_by(a,b) |> summarise(mean=mean(.data[[resp]]),se=sd(.data[[resp]])/sqrt(n()),.groups='drop')
    expect_equal(stats$.ta_mean,ref$mean)
    expect_equal(stats$.ta_se,ref$se)
    line <- build_unstratified_lineplot(resp,context,context$data,'a','b',NULL,13,TRUE,TRUE,TRUE,NULL)$plot
    points <- Filter(function(layer) inherits(layer$geom,'GeomPoint'),line$layers)
    expect_true(length(points)>0)
    expect_setequal(rownames(points[[1]]$data),rownames(used))
  }
  # Range calculation must not restrict later responses to the first response's rows.
  context <- initialize_anova_plot_context(d,info,list())
  limits <- compute_lineplot_shared_limits(context,context$data,'a','b',include_raw=TRUE)
  expect_gte(max(limits),10000)
})

test_that('annotation identities retain punctuation and custom orders in nested comparisons', {
  for (levels in list(c('reference','Treatment (1)','Treatment 1'), c('0','2','1'),
      c('ref - other','dose A-B','dose (C)'), c('Z (0)','Y space','X-hyphen'))) {
    d <- expand.grid(a=factor(c('B','A'),levels=c('B','A')),b=factor(levels,levels=levels),rep=1:10)
    d$y <- ifelse(d$b==levels[2],100,0)+d$rep/10
    info <- prepare_stratified_anova(d,'y','twoway_anova','a',c('B','A'),'b',levels)
    out <- prepare_anova_outputs(info$models$y$model,c('a','b'))
    identities <- attr(out$posthoc_table,'comparison_levels')
    expect_identical(identities$level,rep(levels[-1],2))
    expect_identical(identities$reference,rep(levels[1],4))
    stats <- anova_summarise_stats(d,'y','a','b')
    p <- build_two_factor_barplot(stats,'','a','b',NULL,13,out$posthoc_table)
    positions <- extract_bar_positions(p,'a','b')
    annotations <- ggplot_build(p)$data[[3]]
    expect_equal(nrow(annotations),2)
    expect_equal(as.numeric(annotations$x),as.numeric(positions$x[positions$b==levels[2]]))
  }
})

test_that('post-hoc errors are retained in compiled results and partial Word reports', {
  d <- data.frame(y=c(1,3,4,8,9,12),g=factor(rep(c('A','B'),each=3)))
  info <- prepare_stratified_anova(d,'y','oneway_anova','g',c('A','B'))
  local_mocked_bindings(emmeans=function(...) stop('post-hoc reference computation failed'),.package='emmeans')
  compiled <- compile_anova_results(info)
  expect_match(compiled$errors$y,'post-hoc reference computation failed',fixed=TRUE)
  expect_true(nrow(compiled$summary$y)>0)
  file<-tempfile(fileext='.docx');on.exit(unlink(file),add=TRUE)
  download_all_anova_results(info,file)
  expect_match(read_report(file),'post-hoc reference computation failed',fixed=TRUE)
})

test_that('stored convergence diagnostics remain visible without withholding coefficients', {
  d<-expand.grid(subject=factor(1:8),rep=1:4)
  d$x<-d$rep;d$y<-d$x+sin(seq_len(nrow(d)))
  m<-suppressMessages(lmerTest::lmer(y~x+(1|subject),d))
  m@optinfo$conv$lme4$messages <- 'Model failed to converge: regression fixture'
  expect_match(paste(capture.output(render_model_summary('lmm',m)),collapse='\n'),'failed to converge')
  expect_true(nrow(tidy_regression_model(m,'lmm')$summary)>0)
  file<-tempfile(fileext='.docx');on.exit(unlink(file),add=TRUE)
  write_lm_docx_combined(list(list(model=m,response='y')),file)
  expect_match(read_report(file),'failed to converge')
})

test_that('failed model reasons are printed and non-finite responses remain isolated', {
  expect_output(print_anova_summary_and_posthoc(list(model=NULL,error='not enough complete cases'),'g'),
    'not enough complete cases')
  d<-data.frame(g=factor(rep(c('A','B'),each=4)),good=(1:8)^1.2,
    bad=c(Inf,2:8),missing=rep(NA_real_,8),constant=1)
  info<-fit_all_models(d,c('good','bad','missing','constant'),'`g`',list(var=NULL),'lm',TRUE)
  expect_identical(info$success_responses,'good')
  expect_setequal(info$error_responses,c('bad','missing','constant'))
  for(resp in info$error_responses)expect_true(nzchar(info$errors[[resp]]))
})

test_that('two-way and mixed-model modules keep valid response/stratum results', {
  d <- expand.grid(a=factor(c('A','B')),b=factor(c('X','Y')),subject=factor(1:5),rep=1:2)
  d$y <- as.integer(d$a)*3+as.integer(d$b)+as.integer(d$subject)/3+sin(seq_len(nrow(d)))
  d$constant <- 1
  d$missing <- NA_real_
  d$sparse <- NA_real_; d$sparse[1] <- 1
  d$stratum <- ifelse(d$rep==1,'good','bad')
  d$a[d$stratum=='bad'] <- 'A'
  testServer(two_way_anova_server,args=list(filtered_data=reactive(d)),{
    session$setInputs(factor1='a',order1=c('A','B'),factor2='b',order2=c('X','Y'),
      `response-multi_resp`=TRUE,`response-response`=c('y','constant','missing','sparse'),
      `strat-stratify_var`='stratum',`strat-strata_order`=c('good','bad'),run=1)
    info <- models()
    expect_s3_class(info$models$good$y$model,'lm')
    expect_null(info$models$bad$y$model)
    expect_match(info$models$good$sparse$error,'complete observations')
    expect_match(info$models$good$constant$error,'variance')
  })
  testServer(regression_server,args=list(data=reactive(d),engine='lmm',allow_multi_response=TRUE),{
    session$setInputs(fixed=c('a','b'),order_a=c('A','B'),order_b=c('X','Y'),random='subject',
      `response-multi_resp`=TRUE,`response-response`=c('y','constant','missing','sparse'),
      `strat-stratify_var`='stratum',`strat-strata_order`=c('good','bad'),run=1)
    info <- models()
    expect_identical(info$success_responses,'y')
    expect_s4_class(info$fits$y$strata[[1]]$model,'lmerModLmerTest')
    expect_null(info$fits$y$strata[[2]]$model)
    expect_true(nzchar(info$fits$y$strata[[2]]$error))
    file<-tempfile(fileext='.docx');on.exit(unlink(file),add=TRUE)
    write_lm_docx_combined(info$flat_models,file)
    text<-read_report(file)
    expect_match(text,'y \\(bad\\)')
    expect_match(text,'constant')
    expect_match(text,'sparse')
  })
})

test_that('excluded levels and missing strata never contribute plotted observations', {
  d<-data.frame(g=factor(rep(c('A','B','C'),each=4)),s=rep(c('one','two'),6),
    y=c(1:8,1001:1004))
  d$s[1]<-NA
  info<-prepare_stratified_anova(d,'y','oneway_anova','g',c('B','A'),
    stratification=list(var='s',levels=c('two','one')))
  context<-initialize_anova_plot_context(d,info,list())
  for(stratum in context$strata_levels) {
    used<-anova_observations(context$data,'y','g',NULL,context,stratum)
    expect_false(anyNA(used$g))
    expect_false(anyNA(used$s))
    expect_true(all(used$s==stratum))
    expect_lt(max(used$y),1000)
    expect_identical(rownames(used),rownames(model.frame(info$models[[stratum]]$y$model)))
  }
})

test_that('failed Type III extraction does not prevent exporting available coefficients', {
  d<-data.frame(x=1:12,z=2*(1:12),y=(1:12)^1.3)
  aliased<-reg_fit_model('y',c('`x`','`z`'),d)
  valid<-reg_fit_model('y','`x`',d)
  for(entries in list(list(list(model=aliased,response='aliased')),
      list(list(model=aliased,response='aliased'),list(model=valid,response='valid')))) {
    file<-tempfile(fileext='.docx');on.exit(unlink(file),add=TRUE)
    write_lm_docx_combined(entries,file)
    text<-read_report(file)
    expect_match(text,'aliased')
    expect_match(text,'Type III tests failed',fixed=TRUE)
    expect_match(text,'Model Coefficients',fixed=TRUE)
  }
})

test_that('Excel-style tibbles cannot shift plotted values after complete-case selection', {
  d<-tibble::tibble(g=factor(c('A','A','B','B','B')),y=c(NA,2,4,6,8),
    other=c(1,NA,3,5,7))
  info<-prepare_stratified_anova(d,c('y','other'),'oneway_anova','g',c('A','B'))
  context<-initialize_anova_plot_context(d,info,list())
  plot<-plot_anova_boxplot(d,info)$plot
  for(resp in info$responses) {
    used<-anova_observations(context$data,resp,'g',NULL,context)
    expected<-model.frame(info$models[[resp]]$model)
    expect_equal(used[[resp]],expected[[resp]])
    expect_identical(used$g,expected$g)
    panel<-plot[[match(resp,info$responses)]]
    expect_equal(panel$data[[resp]],expected[[resp]])
    expect_false(anyNA(panel$data[[resp]]))
  }
})

test_that('pooled-model significance remains visible when a group SE is undefined', {
  d<-data.frame(g=factor(c('A','A','A','B')),y=c(1,2,3,100))
  info<-prepare_stratified_anova(d,'y','oneway_anova','g',c('A','B'))
  out<-prepare_anova_outputs(info$models$y$model,'g')
  expect_lt(out$posthoc_table$p.value,0.05)
  stats<-anova_summarise_stats(d,'y','g',NULL)
  expect_true(is.na(stats$.ta_se[stats$g=='B']))
  p<-build_single_factor_barplot(stats,'','g','red',13,out$posthoc_table)
  expect_true(all(is.finite(ggplot_build(p)$data[[3]]$y)))
})

test_that('ANOVA preview and PNG cannot retain a different fitted analysis', {
  d<-expand.grid(a=factor(c('A','B')),b=factor(c('X','Y')),rep=1:4)
  d$y<-as.integer(d$a)*3+as.integer(d$b)+sin(seq_len(nrow(d)))
  for(kind in c('oneway','twoway')) {
    info<-prepare_stratified_anova(d,'y',paste0(kind,'_anova'),'a',c('A','B'),
      if(kind=='twoway')'b' else NULL,if(kind=='twoway')c('X','Y') else NULL)
    fit<-reactiveVal(info)
    server<-if(kind=='oneway')visualize_oneway_server else visualize_twoway_server
    testServer(server,args=list(filtered_data=reactive(d),model_info=fit),{
      session$setInputs(plot_type='boxplot',plot_width=400,plot_height=300,plot_base_size=13)
      expect_false(is.null(stored$plot))
      expect_true(file.exists(output$download_plot))
      session$setInputs(plot_width=100)
      # Last valid appearance is still usable for the same analysis.
      expect_true(file.exists(output$download_plot))
      changed_data<-d
      changed_data$y<-d$y+100
      changed<-prepare_stratified_anova(changed_data,'y',paste0(kind,'_anova'),'a',c('A','B'),
        if(kind=='twoway')'b' else NULL,if(kind=='twoway')c('X','Y') else NULL)
      fit(changed);session$flushReact()
      expect_error(output$plot, class="shiny.silent.error")
      expect_error(output$download_plot,'Run|current|analysis',ignore.case=TRUE)
      fit(NULL);session$flushReact()
      expect_error(output$plot, class="shiny.silent.error")
      expect_error(output$download_plot,'Run|current|analysis',ignore.case=TRUE)
      fit(info);session$setInputs(plot_width=450)
      expect_true(file.exists(output$download_plot))
    })
  }
})
