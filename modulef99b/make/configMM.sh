#!/bin/sh
# configure.sh : Initialise toutes les variables utilisees par  
# le Makefile pour l'installation de Modulef 
#
racine=$1
machine=$2
version=$3
config=$4
majmin=$5
#
# Ecriture du fichier $config et determination des autres variables
rm -f $config
>>$config echo "#         INITIALISATION DES VARIABLES NECESSAIRE A L'INSTALLATION"
>>$config echo "#         --------------------------------------------------------"
>>$config echo ""
>>$config echo ""
>>$config echo "# MR : racine du repertoire ou est installe modulef"
>>$config echo "MR=$racine" 
>>$config echo "# MM : nom de la machine"
>>$config echo "MM=$machine"
>>$config echo "# MV : nom de la version"
>>$config echo "MV=$version"
>>$config echo ""
>>$config echo "##  --- SHELL Script"
>>$config echo "##      ------------"
>>$config echo ""
>>$config echo "SHELL=/bin/sh"
>>$config echo ""
>>$config echo "##  --- Commande de compilation de sources Fortran"
>>$config echo "##      ------------------------------------------"
>>$config echo ""
>>$config echo "# F77 : commande pour compiler du source Fortran"
case $machine in
    rs6000) >>$config echo "F77=xlf" ;;
     hp700) >>$config echo "F77=fort77" ;;
      cray) >>$config echo "F77=cf77" ;;
     linux) >>$config echo "F77=g77" ;;
         *) >>$config echo "F77=f77" ;;
esac
# sur hp700 ne pas utiliser l'option -C qui verifie la taille des
# commons car dans emc2 certains commons ne sont pas de meme taille
# (pour pouvoir modifier la valeur de certains parametres)
#
>>$config echo ""
>>$config echo "# F77FLAGS : option de compilation pour le Fortran"
case $machine in
    apollo) >>$config echo "F77FLAGS=-c -W0,-opt,1,-inline,'!',-overlap,dd,dc,-indexl,-pic" '-W0,-idir,$(MR)/ascii/$(MV)/s/include' ;;
    silico) >>$config echo 'F77FLAGS=-c -G 3 -col72 -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr -Nl250' ;;
    rs6000) >>$config echo 'F77FLAGS=-c  -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr  -qcharlen=1023 -qsource -qnoextname -NQ40000 -NT60000 -ND3200' ;;
     hp700) >>$config echo 'F77FLAGS=-c -O +B +Z -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr' ;;
      cray) >>$config echo 'F77FLAGS=-c -Wf"-dp" -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr' ;;
       sun) >>$config echo 'F77FLAGS=-c  -O -ansi -cg89 -i4 -temp=/tmp -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr' ;;
   solaris) >>$config echo 'F77FLAGS=-c  -O -ansi -i4 -temp=/tmp -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr' ;;
       cvx) >>$config echo 'F77FLAGS=-c  -fi -72 -O2 -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr' ;;
     alpha) >>$config echo 'F77FLAGS=-c -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr' ;;
    ultrix) >>$config echo 'F77FLAGS=-c  -G 3 -col72 -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr' ;;
         *) >>$config echo 'F77FLAGS=-c  -I$(MR)/ascii/$(MV)/s/include -I$(MR)/ascii/$(MV)/s/fmt_ -I$(MR)/ascii/$(MV)/s/fmt_fr' ;;
esac
>>$config echo ""
>>$config echo "##  --- Commande de compilation de sources C"
>>$config echo "##      ------------------------------------"
>>$config echo ""
>>$config echo "# CC : commande pour compiler du source C"
case $machine in
  linux) >>$config echo "CC=gcc" ;;
  *)  >>$config echo "CC=cc" ;;
esac

>>$config echo ""
>>$config echo "# CCFLAGS : option de compilation pour le C"
case $machine in
   apollo) >>$config echo "CCFLAGS=-c -O -A ansi -A systype,bsd4.3 -W0,-indexl,-pic  -a -r -D$(MM) -I$(MR)/ascii/$(MV)/s/include" ;;
  silico*) >>$config echo "CCFLAGS=-c -O  -D_SILICO_ " ;; 
   rs6000) >>$config echo "CCFLAGS=-c -O  -DF77_NO_UNDER_SCORE " ;; 
    hp700) >>$config echo "CCFLAGS=-c -O  +Z  -DF77_NO_UNDER_SCORE " ;; 
     cray) >>$config echo "CCFLAGS=-c -DF77_NO_UNDER_SCORE -D__STDC__ " ;; 
 sun|sun*) >>$config echo "# il est peut etre necessaire d'ajouter -I/usr/openwin/include"
           >>$config echo "CCFLAGS=-c" ;;
  solaris) >>$config echo "CCFLAGS=-c " ;;
    alpha) >>$config echo "CCFLAGS=-c -O" ;;
   ultrix) >>$config echo "CCFLAGS=-c" ;;
        *) >>$config echo "CCFLAGS=-c " ;;
esac
>>$config echo "# CIFLAGS : chemin de recherche pour les fichiers d'include"
>>$config echo ""
case $machine in
   apollo) >>$config echo 'CIFLAGS=-W0,-idir,$(MR)/ascii/$(MV)/s/include' ;;
    hp700) >>$config echo 'CIFLAGS=-I$(MR)/ascii/$(MV)/s/include  -I/usr/include/X11R5'
           >>$config echo "# Verifiez que le lieu ou se trouvent les includes et les librairies X11"
           >>$config echo "#  (vous pouvez disposer de la version"
           >>$config echo "# 	   X11R4 ou X11R5)" ;;
 sun|sun*) >>$config echo 'CIFLAGS=-I$(MR)/ascii/$(MV)/s/include'
           >>$config echo "# Verifiez que le lieu ou se trouvent les includes et les librairies X11"
           >>$config echo "#  (vous pouvez travailler avec openwin, dans ce cas ajoutez -I/usr/openwin/include)" ;;
 solaris) >>$config echo 'CIFLAGS=-I$(MR)/ascii/$(MV)/s/include  -I/usr/openwin/include -I/usr/include' ;;
   *)      >>$config echo 'CIFLAGS=-I$(MR)/ascii/$(MV)/s/include' ;;
esac
>>$config echo ""
>>$config echo "## --- Edition de liens "
>>$config echo "##     ----------------"
>>$config echo ""
>>$config echo "# LINK : commande d'edition de liens pour creer les executables"
case $machine in
    apollo) >>$config echo "LINK=ld -A noallres -A alllooks -A allmarks -A sparse_vm -a -r " 
            >>$config echo "# Cette commande permet lors de l'edition de lien d'avoir des references insatisfaites" ;;
   sun|sun) >>$config echo "LINK=f77 -Bstatic -cg89" ;; 
   solaris) >>$config echo "LINK=f77" 
            >>$config echo "# LINK=f77 -Bstatic" ;; 
    rs6000) >>$config echo "LINK=xlf" ;; 
    silico) >>$config echo "LINK=f77 -G 3" ;; 
     hp700) >>$config echo "LINK=fort77 +FPVZOuiD" ;; 
      cray) >>$config echo "LINK=cf77" ;; 
     alpha) >>$config echo "LINK=f77" ;; 
    ultrix) >>$config echo "LINK=f77 -G 3" ;; 
     linux) >>$config echo "LINK=g77" ;; 
         *) >>$config echo "LINK=f77" ;; 
esac
# sous solaris
#LINK=f77
>>$config echo ""
>>$config echo "# CPPFLAGS : chemin de recherche des librairies objets"
>>$config echo 'CPPFLAGS=-L$(MR)/$(MM)/$(MV)/lib'
>>$config echo ""
>>$config echo "# STDLIB : bibliotheques Systeme a inclure lors de l'edition de liens"
>>$config echo "# Depend des peripheriques graphiques que vous choisirez"
case $machine in
   apollo)   >>$config echo "STDLIB=" ;;
   dec)      >>$config echo "STDLIB=-lX11F77 -lX11 -lXext" ;;
   sun|sun*) >>$config echo "STDLIB=-lX11"
             >>$config echo "# initialisez STDLIB a -L/usr/openwin/lib -lX11 si vous travaillez sous openwin";;
   solaris)  >>$config echo "STDLIB=-L/usr/openwin/lib -lX11  -lnsl  -lm -lc"
             >>$config echo "# ou bien si LINK=f77 -Bstatic :"
             >>$config echo "#STDLIB=-L/usr/openwin/lib -lX11 -lsocket -lnsl -lw -lintl -lm -lc -Bdynamic -ldl";;
   silico*)  >>$config echo "STDLIB=-lX11 -lsun" ;;
   rs6000)   >>$config echo "STDLIB=-lX11 -lc" ;;
   hp700)    >>$config echo "STDLIB=-L/usr/lib/X11R5 -lX11 -lm" ;;
   alpha)    >>$config echo "STDLIB=-lX11 -lm" ;;
   *)        >>$config echo "STDLIB=-L/usr/X11/lib -lX11" ;;
esac
# sous solaris
#STDLIB=-L/usr/openwin/lib -lX11 -lsocket -ldl -lnsl -lw -lintl -lm -lc
>>$config echo ""
>>$config echo "## --- Commandes d'archivage "
>>$config echo "##     ---------------------"
>>$config echo ""
>>$config echo "AR=ar"
>>$config echo "ARFLAGS=rv"
>>$config echo ""
>>$config echo "## --- Commande ranlib "
>>$config echo "##     ----------------"
>>$config echo ""
case $machine in 
   silico*) >>$config echo "RANLIB=" ;;
   solaris) >>$config echo "RANLIB=ar ts" ;;
         *) >>$config echo "RANLIB=ranlib" ;;
esac
>>$config echo ""
>>$config echo "## --- Traduction des format d'impression des sources en anglais"
>>$config echo "##     ---------------------------------------------------------"
>>$config echo "# By default Modulef is in french"
>>$config echo "# You wish that Modulef subroutines are translated"
>>$config echo "#   - in english, set LANGUAGE like this :"
>>$config echo "# LANGUAGE=GB"
>>$config echo "# and, in the function IINFO (library u_$machine) "
>>$config echo "# set  IINFO to 1 for the keyword LANGUE"
>>$config echo "# "
>>$config echo "# Par defaut Modulef est en francais"
>>$config echo "# Vous souhaitez que les sous-programmes Modulef soient traduits"
>>$config echo "#   - en francais, initialisez LANGUAGE  :"
>>$config echo "# LANGUAGE=F"
>>$config echo "# et, dans la fonction IINFO (bibliotheque u_$machine)" 
>>$config echo "# initialisez IINFO a 0 pour le mot cle LANGUE"
>>$config echo "# "
>>$config echo "LANGUAGE=\"\""
>>$config echo ""
>>$config echo "## --- Bibliotheques specifiques"
>>$config echo "##     -------------------------"
>>$config echo ""
>>$config echo "# BLAS : indique si la bibliotheques BLAS (Basic Linear Algebra"
>>$config echo "# Softwar) existe deja dans le systeme, il est alors inutile de"
>>$config echo "# compiler la bibliotheque blas_mod (par exemple sur Cray)"
>>$config echo "## BLAS=\"\"       (ie blas_mod ne sera pas compilee)" 
>>$config echo "## BLAS=blas_mod   (ie blas_mod sera compilee)" 
case $machine in
   cray|cvx) >>$config echo "BLAS=\"\"";;
   *)    >>$config echo "BLAS=blas_mod" ;;
esac
>>$config echo ""
>>$config echo "# ZZZZ : variable indiquant si la bibliotheque"
>>$config echo "# zzzz_mod contenant les sous-programmes utilisateurs sera compile"
>>$config echo "# Si votre machine accepte les references insatisfaites"
>>$config echo "# il est inutile de compiler zzzz_mod"
>>$config echo "## ZZZZ=\"\"         (ie zzzz_mod ne sera pas compilee)" 
>>$config echo "## ZZZZ=zzzz_mod   (ie zzzz_mod sera compilee)" 
case $machine in
   apollo) >>$config echo "ZZZZ=\"\"" ;;
        *) >> $config echo "ZZZZ=zzzz_mod" ;;
esac
>>$config echo ""
>>$config echo 'FF3D=p_l$(MM)'
>>$config echo ""
if [ -d $racine/ascii/$version/s/u_$machine ]
then >>$config echo 'UTIL=u_$(MM)'
else case $machine in
       sun*) >>$config echo "UTIL=u_sun" ;;
          *) >>$config echo "UTIL=u_mod" ;;
      esac
fi
>>$config echo ""
>>$config echo "## --- Liste des executable a creer"
>>$config echo "##     ----------------------------"
>>$config echo ""
>>$config echo "# La variable PPAL indique quels executables vous desirez creer"
>>$config echo "# PPAL=tout          # tous les executables contenus dans la "
>>$config echo "#                    bibliotheques ppal"
>>$config echo "# PPAL=nofoxx toutxx # les executables contenus dans"
>>$config echo "#                    # la variable PPAL seront crees"
>>$config echo "PPAL=PP_apnoxx PP_apn3xx PP_comaxx PP_fomixx \
PP_thelxx PP_thecxx PP_cobdxx PP_cholxx  PP_gradxx PP_crouxx PP_normxx \
PP_fluxxx PP_strexx PP_imagxx PP_nofoxx PP_impoxx PP_visu PP_emc2 \
PP_trnoxx  PP_trmcxx  PP_refexx  PP_trc3xx PP_trstxx"
>>$config echo ""
>>$config echo "# MAXSUB : variable indiquant a partir de combien de "
>>$config echo "# fichiers .f ou .c, l'on doit creer plusieurs Makefile "
>>$config echo "# pour compiler une bibliotheque source (pour eviter "
>>$config echo "# d\'avoir une ligne de dependance trop longue)"
>>$config echo "MAXSUB=330" 

>>$config echo ""
>>$config echo "#TYPEMAKE :"
>>$config echo "#   Par defaut"
>>$config echo "#     TYPEMAKE=makeMakefile.bb"
>>$config echo "#   on suppose que vous travaillez avec le GNU make"
>>$config echo "#   ie la syntaxe %.o%.f est acceptee dans les Makefile"
>>$config echo "#"
>>$config echo "#   si le message : "
>>$config echo "#           Make: Null archive name '(%.o)'.  Stop."
>>$config echo "#   apparait a la compilation, initialisez"
>>$config echo "#   TYPEMAKE a  makeMakefile "
>>$config echo "#"
>>$config echo "#   sur Dec Alpha si vous utilisez /bin/make"
>>$config echo "#   et si le message : "
>>$config echo "#        echo PB d'execution; exit 1"
>>$config echo "#   apparait a la compilation"
>>$config echo "#   alors que TYPEMAKE a ete initialise a makeMakefile"
>>$config echo "#   initialisez TYPEMAKE  makeMakefile-cfo "
>>$config echo "#"
>>$config echo "#  Dans tous les cas si vous modifiez TYPEMAKE apres "
>>$config echo "#  avoir obtenu un message d'erreur lors de la compilation"
>>$config echo "#  des bibliotheques, lancez la commande "
>>$config echo "#  make clean"
>>$config echo "#  avant de relancez les compilations de la facon suivante"
>>$config echo "#  make librairies executables TEST POBA POBV gestion"
>>$config echo "TYPEMAKE=makeMakefile.bb"

>>$config echo ""
>>$config echo "# MAJMIN  permet de remplacer tous les caracteres majuscules" 
>>$config echo "# en caracteres minuscules"
if [ -s $majmin ]
then if grep "'" $majmin >/dev/null
     then >>$config echo `cat "$majmin" |sed -e 's/^/MAJMIN=\"/' |sed -e 's/$/\"/'`
     else >>$config cat $majmin | awk -f $racine/make/test_maj_min.awk
     fi
else >>$config echo 'MAJMIN=""'
     echo ""
     echo " ATTENTION la commande permettant de remplacer tous les "
     echo " caracteres majuscules d'un fichier en caracteres minuscules" 
     echo " n'a pas ete trouve !!"
     echo " Vous devez rechercher cette commande avant de poursuivre"
     echo " le point 3 de l'installation."
     echo " Une fois cette commande trouvee, initialisez la variable"
     echo " MAJMIN  du fichier $racine/make/Install$machine/M_config"
     echo " a cette commande."
     echo " Pour tester cette commande vous pouvez utiliser les "
     echo " fichiers :"
     echo "   - $racine/make/test_maj : texte en majuscules "
     echo "   - $racine/make/test_min : le meme texte en minuscules"
     echo ""
fi
