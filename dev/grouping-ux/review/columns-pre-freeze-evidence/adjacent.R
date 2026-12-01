setwd('/Users/zauner/Documents/Arbeit/12-TUM/LightLogR/LightLogWeb');pkgload::load_all('.',quiet=TRUE);source('dev/grouping-ux/column-fixtures.R')
r<-m9_column_fixture();raw<-unserialize(r$raw_payload);ctx<-preparation_context(r,raw)
cat(R.version.string,'\n');cat('columns source hash:',digest::digest(file='R/preparation-columns.R',algo='sha256'),'\n')
field<-names(Filter(function(x)x$field=='cohort',ctx$metadata_columns$fields))[[1L]]
st<-new_preparation_step('add_metadata',list(field=field,layer='effective',output='cohort'),ctx)
empty<-evaluate_preparation(raw[FALSE,],new_recipe(list(st)),ctx)
cat('Empty metadata rows:',nrow(empty),'type:',typeof(empty$cohort),'\n');stopifnot(nrow(empty)==0L,is.character(empty$cohort))
latfield<-names(Filter(function(x)x$field=='latitude',ctx$metadata_columns$fields))[[1L]]
a<-new_preparation_step('add_metadata',list(field=latfield,layer='effective',output='latitude value'),ctx)
nextctx<-preparation_recipe_context(ctx,new_recipe(list(a)))
cat('Nonsyntactic numeric variable catalog:');str(nextctx$variables[['latitude value']]);cat('Offered as measurement:','latitude value'%in%nextctx$measurements,'\n')
out<-evaluate_preparation(raw,new_recipe(list(a)),ctx);cat('Actual value type:',typeof(out[['latitude value']]),'\n')
b<-new_preparation_step('calibrate',list(variable='latitude value',multiplier=2,offset=0,reference='',output='latitude_twice'),ctx)
tryCatch({out2<-evaluate_preparation(raw,new_recipe(list(a,b)),ctx);cat('Calibration succeeded\n')},error=function(e)cat('CALIBRATION ERROR:',conditionMessage(e),'\n'))
