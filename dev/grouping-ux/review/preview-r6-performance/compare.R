p <- '/private/tmp/llw-m9-s6-r6-performance-review'
a <- read.csv(file.path(p,'r6-timings.csv')); b <- read.csv(file.path(p,'prior_editor-timings.csv'))
wa <- a$median[a$case=='worker_view_full']; wb <- b$median[b$case=='worker_view_full']
sink(file.path(p,'comparison-output.txt'))
cat('Worker R6 / prior medians:',wa,wb,'; delta=',wa-wb,'; ratio=',wa/wb,'\n')
cat('Before+after full membership medians:',sum(a$median[a$case %in% c('group_stage_before_full','group_stage_after_full')]),'\n')
cat('PNG measurement+strip medians:',sum(a$median[a$case %in% c('measurement_plot_png_groups_on','membership_strip_png')]),'\n')
cat('Base day+cached membership slice medians:',sum(a$median[a$case %in% c('base_day_slice','cached_stage_day_slice_pair')]),'\n')
sink()
