#!/bin/sh
# traduction de programmes conversationnels en anglais

but=$1
MR=$2
MV=$3
GB=$4
MM=$5
BABEL=$MR/make/Install$MM/babel

case $but in 
  trad) repertoire=`echo $6 |sed -e 's/trad_//'` ;;
   ori) repertoire=`echo $6 |sed -e 's/trad_o_//'` ;;
esac

but=$6

cd $MR/ascii/$MV/s

case $repertoire in
  p_genera) ;;
     p_x11)  ;;
  p_script)  ;;
     u_$MM) ;;
       p_*) exit 0 ;;
       u_*) exit 0 ;;
      tesd) exit 0 ;;
      ppad) exit 0 ;;
esac
cd  $repertoire
chmod u+rw .
find . -name '*.f' -exec chmod  u+rw {} \;
find . -name '*.ftn' -exec chmod  u+rw {} \;
find . -name '*.original' -exec chmod  u+rw {} \;
find . -name '*.ins' -exec chmod  u+rw {} \;
find . -name '*.boutons' -exec chmod  u+rw {} \;
find . -name '*.menus' -exec chmod  u+rw {} \;
find . -name '*.grammaire' -exec chmod  u+rw {} \;

case $but in
trad_o_*) for fic in `ls *.original` 
      do if [ -s $fic ] 
         then cp $fic `basename $fic .original`
         fi
      done ;;
trad_include) 
      for fic in `ls *.ins *.boutons *.menus` 
      do 
        nom=$fic
        if <$nom $BABEL -$GB >$nom.ftn 
        then 
          if diff -s  $nom.ftn $nom >/dev/null 
          then rm -f $nom.ftn  
          else mv  $nom $nom.original
               cp  $nom.ftn $nom
               rm -f $nom.ftn
          fi
        else echo " Probleme de traduction de $nom dans la bibliotheque $i"
        fi
      done ;;
trad_gram) 
      exit 0
      for fic in `ls *.grammaire` 
      do 
        nom=$fic
        if <$nom $BABEL -$GB >$nom.ftn 
        then 
          if diff -s  $nom.ftn $nom >/dev/null 
          then rm -f $nom.ftn  
          else mv  $nom $nom.original
               cp  $nom.ftn $nom
               rm -f $nom.ftn
          fi
        else echo " Probleme de traduction de $nom dans la bibliotheque $i"
        fi
      done ;;
trad_*) for fic in `ls *.f` 
      do 
        nom=`basename $fic .f`
        if <$nom.f $BABEL -$GB >$nom.ftn 
        then 
          if diff -s  $nom.ftn $nom.f >/dev/null 
          then rm -f $nom.ftn  
          else mv  $nom.f $nom.f.original
               cp  $nom.ftn $nom.f
               rm -f $nom.ftn
          fi
        else echo " Probleme de traduction de $nom.f dans la bibliotheque $i"
        fi
      done ;;
esac
       
find . -name '*.f' -exec chmod  u-w {} \;
find . -name '*.ftn' -exec chmod  u-w {} \;
find . -name '*.original' -exec chmod  u-w {} \;
find . -name '*.ins' -exec chmod  u-w {} \;
find . -name '*.menus' -exec chmod  u-w {} \;
find . -name '*.boutons' -exec chmod  u-w {} \;
find . -name '*.grammaire' -exec chmod  u-w {} \;
chmod u-w .
cd ..
exit 0
