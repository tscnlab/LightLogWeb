pkgload::load_all('/private/tmp/llw-m9-final-r3-6b3cmnqr/source',export_all=TRUE,quiet=TRUE)
for (field in c('active_grouping','grouping')) {
  record <- grouping_example_record()
  record$analysis_settings[[field]] <- 'participant'
  initialized <- grouping_initialize_record(record)
  cat(field,': new initial spec=',paste(initialized$analysis_settings$initial_grouping$keys,collapse=','),
      '; old Dashboard=',dashboard_grouping_summary(record)$detail,
      '; new Dashboard=',dashboard_grouping_summary(initialized)$detail,'\n')
}
