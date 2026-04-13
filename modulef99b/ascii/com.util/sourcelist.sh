#!/bin/sh
# sourcelist.sh : creation de la liste des fichiers source avec le nom de la 
# bibliotheque dans laquelle ils sont ranges.

MR=$1
MM=$2
MV=$3
sourcelist=$4
liste=$MR/$MM/$MV/etc/liblist
cd $MR/ascii/$MV/s 

null=/tmp/source.$$
cp $liste $null
for i in  ppal ppad test tesd include zzzz_modele
do
  echo "$i" >> $null
done

for i in `cat $null | sort -u`
do if [ -d $i ]
   then
      cd $i
      pwd 1>&2
      for j in *
      do echo $j $i
      done
      cd $MR/ascii/$MV/s
   fi
done > $sourcelist 
rm $null
exit 0

