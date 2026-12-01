probe_root <- '/private/tmp/llw-m9-s6-combined-r7-review'
for (script in c('adjacent.R','qualification-cache.R','search-schema.R','extra-boundaries.R')) {
 cat('\nINDEPENDENT PROBE FILE:',script,'\n')
 source(file.path(probe_root,script),local=new.env(parent=globalenv()))
}
