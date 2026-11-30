#Include all lines between the lines
#--------------------------------

#!/bin/csh -f
# the input is a specific interferogram directory

cd $1
#ln -s ../mask_def.grd .  #if you are not using a mask_def.grd, comment this out
#ln -s ../landmask.grd .  # if you are not using a landmask.grd, comment this out

#snaphu_interp.csh 0.001 0  # check the snaphu_interp.csh page to choose proper values
pwd
echo "snaphu.csh 0.001 0 $2"
snaphu.csh 0.001 0 $2

cd ../
