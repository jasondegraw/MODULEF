#!/bin/sh
# $1  : nom du fichier Makefile a creer
# $2  : nombre maximum de fichiers .fc par Makefile
# $3  : nom complet de la bibliotheque de travail
makefile=$1
MAXSUB=$2
mslib=$3
NBFIC_MAKE=""
MAXSUB_MAKE=""
if [ -f  $makefile ]
then 
    if grep '# Nombre_de_fichiers_\.fc' $makefile
    then NBFIC_MAKE=`grep '# Nombre_de_fichiers_\.fc' $makefile |\
                                  awk -F: '{printf"%s",$2}'`
    else \rm -f $makefile ; exit 0 
    fi
    if grep '# Valeur_de_MAXSUB' $makefile
    then MAXSUB_MAKE=`grep '# Valeur_de_MAXSUB' $makefile |\
                                 awk -F: '{printf"%s",$2}'`
    else \rm -f $makefile ; exit 0 
    fi
    NBFIC=`(cd $mslib ; \ls *.[fc] | wc -w )`
    if [ $NBFIC -ne $NBFIC_MAKE ]
    then \rm -f $makefile
    fi
    if [ $MAXSUB_MAKE -ne $MAXSUB ]
    then if [ $MAXSUB_MAKE -lt $MAXSUB ]
         then if [ $MAXSUB_MAKE -lt $NBFIC ] 
              then \rm -f $makefile
              fi
         else \rm -f $makefile
         fi
    fi
fi



