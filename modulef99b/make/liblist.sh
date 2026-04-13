#!/bin/sh
# liblist.sh : cree la liste triee des bibliotheques

liblist=$1
MM=$2
ms=$3
periphin=$4
periph=$5
BLAS=$6
if [ -f $liblist ]
then rm -f $liblist
fi

>>$liblist echo batc
>>$liblist echo bihm
>>$liblist echo plma
>>$liblist echo conw
>>$liblist echo comp
>>$liblist echo menw
>>$liblist echo cont
>>$liblist echo conv
>>$liblist echo elnl
>>$liblist echo evol
>>$liblist echo trac
>>$liblist echo cosd
>>$liblist echo visu
>>$liblist echo bout
>>$liblist echo flui
>>$liblist echo calc
>>$liblist echo elas
>>$liblist echo reso
>>$liblist echo elcp
>>$liblist echo emc2
>>$liblist echo menu
>>$liblist echo nop2
>>$liblist echo nop3
>>$liblist echo piez
>>$liblist echo resd
>>$liblist echo resr
>>$liblist echo ther
>>$liblist echo ela2
>>$liblist echo ela3
>>$liblist echo magn
>>$liblist echo nopo
>>$liblist echo poba
>>$liblist echo resb
>>$liblist echo vis3
>>$liblist echo resc
>>$liblist echo symo
>>$liblist echo bnf3
>>$liblist echo lang
>>$liblist echo aloc
>>$liblist echo lisp
>>$liblist echo utsd
>>$liblist echo ft3d

# PERIPHERIQUES FORTRAN 3D
>>$liblist echo p_l$MM
< $periphin $periph -numero 3 | sort -u >> $liblist
>>$liblist echo p_genera

>>$liblist echo ft3d


# INCLUSION DE LA BIBLIOTHEQUE UTIL_x 
# ou x represente le nom de la machine d'installation
if [ -d $ms/u_$MM ]
then
   >>$liblist echo u_$MM
else
   case $MM in
     sun*) >>$liblist echo u_sun      ;;
     *)    >>$liblist echo u_mod ;;
   esac
fi

# INCLUSION OU NON DE LA BIBLIOTHEQUE  zzzz_mod
# SUR  apollo LA BIBLIOTHEQUE zzzz_mod NE SERA PAS DANS LA LISTE
if [ ! $MM = apollo ]
then 
   >>$liblist echo zzzz_mod
fi

>>$liblist echo utii

# INCLUSION OU NON DE LA BIBLIOTHEQUE blas_mod
if [ ! -z "$BLAS" ]
then 
    >>$liblist echo $BLAS
fi


# INCLUSION DE LA BIBLIOTHEQUE UTIL_x 
# ou x represente le nom de la machine d'installation
if [ -d $ms/u_$MM ]
then
   >>$liblist echo u_$MM
else
   case $MM in
     sun*) >>$liblist echo u_sun      ;;
     *)    >>$liblist echo u_mod ;;
   esac
fi


