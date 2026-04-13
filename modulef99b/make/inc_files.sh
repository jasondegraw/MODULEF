#!/bin/sh
lieu=$1   # ou faire le lien
sources=$2 

#on nettoie lieu
if [ ! -d $lieu ] 
then mkdir $lieu 
else cd $lieu ;\rm -f * 
fi 

#on fait le lien 
cd  $lieu
for i in `ls $sources` 
do ln -s $sources/$i .  
done 


