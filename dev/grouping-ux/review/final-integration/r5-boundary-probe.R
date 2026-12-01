options(width=130)
root <- '/private/tmp/llw-m9-final-r5-9m8e6olf/source'
pkgload::load_all(root, export_all=TRUE, quiet=TRUE)
source(file.path(root,'tests/testthat/helper-milestone-8.R'))
cat('Source:',root,'\n',R.version.string,'\n')
for(p in c('shiny','dplyr','LightLogR','jsonlite')) cat(p,as.character(packageVersion(p)),'\n')
n <- 0L
check <- function(value,label){stopifnot(isTRUE(value)); n <<- n+1L;cat('PASS',label,'\n')}
base <- grouping_example_record()
fresh <- grouping_initialize_record(base)
check(identical(fresh$analysis_settings$initial_grouping,new_grouping_spec()),'fresh defaults')
check(identical(fresh$raw_payload,base$raw_payload) && identical(fresh$prepared_payload,base$prepared_payload),'fresh default leaves payloads')
pooled <- base; pooled$analysis_settings$initial_grouping <- new_grouping_spec(character())
check(identical(grouping_initialize_record(pooled),pooled),'explicit pooling preserved')
check(grouping_evaluate(grouping_source(pooled),grouping_applied_spec(pooled))$groups==1L,'pooled one group')
legacy <- new_dataset_record(dplyr::group_by(dataset_raw_data(base),Id),'Legacy',base$source_manifest,
  analysis_settings=list(primary_variable='MEDI'))
legacy$revision <- 1L
check(is.null(grouping_applied_spec(legacy)) && identical(dashboard_grouping_summary(legacy)$state,'legacy'),'applied legacy has explicit readiness')
actual <- evaluate_preparation(dataset_raw_data(legacy),legacy$recipe,m8_context(legacy),details=TRUE)
check(dplyr::n_groups(actual$data)==2L && is.null(actual$grouping),'legacy executor unchanged')
step <- new_preparation_step('grouping',list(action='set',keys='local_date'),m8_context(fresh))
recipe <- new_recipe(list(step))
preview <- m8_preview(fresh,recipe)
staged <- preparation_stage_recipe(fresh,recipe,preparation_binding(fresh))
ref <- grouping_evaluate(grouping_source(fresh),grouping_applied_spec(fresh))$calculation_ref
changed <- grouping_store_plot(staged,new_plot_grouping('pooled'),grouping_source(fresh)$binding)
check(identical(changed$recipe,fresh$recipe) && identical(changed$history,fresh$history) && identical(changed$revision,fresh$revision),'plot does not commit recipe/revision/history')
check(identical(changed$raw_payload,fresh$raw_payload) && identical(changed$prepared_payload,fresh$prepared_payload),'plot leaves payloads')
check(identical(preparation_saved_recipe(changed),recipe),'plot keeps saved recipe draft')
check(identical(grouping_evaluate(grouping_source(changed),grouping_applied_spec(changed))$calculation_ref,ref),'plot leaves metric reference')
applied <- preparation_commit_record(changed,preview$candidate,preview$binding)
check(identical(applied$analysis_settings$plot_grouping$mode,'pooled'),'older Prepare candidate retains newer applied plot')
check(identical(grouping_applied_spec(applied)$keys,'local_date'),'prepared main is committed')
undo <- preparation_commit_record(applied,undo_dataset_record(applied),preparation_binding(applied))
check(identical(undo$analysis_settings$plot_grouping$mode,'pooled'),'Prepare Undo retains current plot')
check(identical(undo$raw_payload,base$raw_payload),'Undo retains source')
err <- tryCatch(grouping_store_plot(applied,new_plot_grouping(),grouping_source(fresh)$binding),error=identity)
check(inherits(err,'error'),'stale prepared binding rejected')
settings <- grouping_settings_from_json(grouping_settings_json(grouping_applied_spec(applied),applied$analysis_settings$plot_grouping))
check(identical(settings$main,grouping_migrate_spec(grouping_applied_spec(applied))) && identical(settings$plot,applied$analysis_settings$plot_grouping),'settings JSON round trip')
# Adjacent compatibility case: legacy revision-zero record with a saved draft.
legacy0 <- legacy; legacy0$revision <- 0L
legacydraft <- preparation_stage_recipe(legacy0,recipe,preparation_binding(legacy0))
check(identical(grouping_initialize_record(legacydraft),legacydraft),'legacy saved draft is not silently initialized')
cat('ADJACENT dashboard saved-draft state:',dashboard_grouping_summary(legacydraft)$state,' detail:',dashboard_grouping_summary(legacydraft)$detail,'\n')
# The plot binding includes consequential effective-unit context.
unit_record <- function(unit) new_dataset_record(dataset_raw_data(base),'Units',base$source_manifest,
  factual_metadata=list(variables=list(MEDI=list(unit=unit))),analysis_settings=list(primary_variable='MEDI'),id=base$id)
u1 <- unit_record('lx'); u2 <- unit_record('W/m2')
b1 <- grouping_source(u1)$binding; b2 <- grouping_source(u2)$binding
cat('ADJACENT unit-context binding differs:',!identical(b1$grouping_context,b2$grouping_context),'\n')
stale <- tryCatch(grouping_store_plot(u2,new_plot_grouping('pooled'),b1),error=identity)
cat('ADJACENT old-context store Apply rejected:',inherits(stale,'error'),'\n')
cat('Passed:',n,'\n')

check(identical(dashboard_grouping_summary(legacydraft)$state,'legacy'),'saved legacy draft readiness')
check(inherits(stale,'error'),'stale effective context rejected')
for(field in c('active_grouping','grouping')) for(value in list(character(), 'participant')) {
  prior <- base; prior$analysis_settings[[field]] <- value
  check(identical(grouping_initialize_record(prior),prior),paste('legacy setting preserved',field,length(value)))
}
check(identical(preparation_recipe_context(m8_context(fresh),new_recipe())[['grouping']],new_grouping_spec()),'initial semantic prefix exposed')
check(is.null(preparation_recipe_context(m8_context(legacy),new_recipe())[['grouping']]),'legacy prefix remains unspecified')
view <- preparation_recipe_view(dataset_prepared_data(fresh),recipe,m8_context(fresh),list(step='only:1'))
grouped <- preparation_group_plot_view(view,TRUE)
check(!grepl('Teal:',paste(grouped$caption,grouped$transformation_note),fixed=TRUE),'group-on copied caption and note match')
check(grepl('Teal: after this step',preparation_group_plot_view(view,FALSE)$caption,fixed=TRUE),'group-off caption stays teal')
cat('Consolidated checks passed:',n,'\n')
