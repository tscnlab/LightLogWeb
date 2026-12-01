source('/private/tmp/llw-m9-s6-preview-r3-review/split-zone-probes.R')
stopifnot(setequal(strip_rows,chart_rows),identical(split$timezone,'America/New_York'))
raw$MEDI[c(3L,7L)] <- NA_real_
r <- new_dataset_record(raw,'Timezone NA alignment audit',new_source_manifest('synthetic',source_timezone='UTC'),
  analysis_settings=list(primary_variable='MEDI',initial_grouping=new_grouping_spec()))
ctx <- preparation_context(r,raw)
step <- new_preparation_step('timezone',list(timezone='America/New_York',method='with',ambiguous='error'),ctx)
base <- preparation_recipe_view(raw,new_recipe(list(step)),ctx,list(id='A',day='2026-01-05'))
on <- preparation_split_view(preparation_group_plot_view(base,TRUE),'source')
off <- preparation_split_view(preparation_group_plot_view(base,FALSE),'source')
cat('\nGAP CHECK on rows/gaps:',nrow(on$plot),nrow(on$gaps),'off rows/gaps:',nrow(off$plot),nrow(off$gaps),'\n')
stopifnot(nrow(on$plot)==19L,nrow(off$plot)==24L,nrow(on$gaps)==1L,nrow(off$gaps)==2L,
  identical(as.numeric(on$gaps$Datetime),as.numeric(raw$Datetime[7L])),identical(off$timezone,'UTC'))
ggplot2::ggplotGrob(preparation_preview_plot(on,ctx))
ggplot2::ggplotGrob(preparation_preview_plot(off,ctx))
empty <- grouping_evaluate(preparation_grouping_source(raw[FALSE,],ctx),new_grouping_spec(character()))
pooled <- grouping_evaluate(preparation_grouping_source(raw,ctx),new_grouping_spec(character()))
empty_text <- as.character(preparation_group_hierarchy_ui(empty))
cat('\nEMPTY:',empty$groups,empty_text,'\n')
stopifnot(grepl('There are no groups',empty_text,fixed=TRUE),
  grepl('one group',as.character(preparation_group_hierarchy_ui(pooled)),fixed=TRUE))
button <- as.character(preparation_step_tools_ui(identity,step,1L,1L))
stopifnot(grepl('aria-label="Step 1 enabled"',button,fixed=TRUE),grepl('aria-checked="true"',button,fixed=TRUE))
step$enabled <- FALSE
button_off <- as.character(preparation_step_tools_ui(identity,step,1L,1L))
stopifnot(grepl('aria-label="Step 1 enabled"',button_off,fixed=TRUE),grepl('aria-checked="false"',button_off,fixed=TRUE))
controls <- as.character(preparation_group_controls_ui(identity))
stopifnot(grepl('Identify a before group on this day',controls,fixed=TRUE),grepl('group_before_detail',controls,fixed=TRUE))
cat('\nPASS: aligned On window and source NA marks; legacy Off window; empty/pooled text; stable checkbox property name; before-identity control present.\n')
