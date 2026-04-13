# Environnent Csh
# affectation des variables de base :

setenv MV sta  
setenv mm $arch

switch ($mm)
case sgi:
     setenv MM silico    
     setenv MR /ig/produit/modulef/MODULEF
breaksw
case c1:
     setenv MM cvx
     setenv MR /ig/produit/modulef/MODULEF
breaksw
case rs6000:
     setenv MM rs6000
     setenv MR /ig/produit/modulef/MODULEF
breaksw
case hp9700:
     setenv MM hp700
     setenv MR /ig/produit/modulef/MODULEF
breaksw
case osf1:
     setenv MM alpha
     setenv MR /ig/produit/modulef/MODULEF
breaksw
default:
     setenv MM $mm
     setenv MR /ig/produit/modulef/MODULEF
endsw

# affectation des autres variables pour abreviation
setenv mb $MR/ascii/com.util
setenv ms $MR/ascii/sta/s
setenv mo $MR/$MM/$MV/lib

set path = ($path $MR/$MM/com.util  $MR/ascii/com.util $MR/$MM/$MV/bin)


# affectation des variables pour les compilations et edition de liens
# Il est possible d'avoir des references non satisfaites lors de l'edition de lien
#           LINK   : commande d'edition de liens
#           LINKR  : commande d'edition de liens avec relocation de bits
#           STDLIB : bibliotheques a inclure lors de l'edition de lien
#           DEST   : option pour rediriger le fichier de sortie
switch ($MM)
case alpha:
   setenv F77 f77
   setenv CC cc
   setenv OPTION_F77 "-c  -I$MR/ascii/$MV/s/include"
   setenv OPTION_CC  "-c -O_ -I$MR/ascii/$MV/s/include"
   setenv LINK  'f77'
   setenv LINKR  'ld -r'
   setenv STDLIB  '-lX11 -lm'
   setenv DEST  '-o ' 
breaksw
case apollo:
   setenv F77 f77
   setenv CC cc
   setenv OPTION_F77 "-c -W0,-opt,1,-inline,\!,-overlap,dd,dc,-indexl,-pic,-idir,$MR/ascii/$MV/s/include"
   setenv OPTION_CC  '-c -O -A ansi -A systype,bsd4.3 -W0,-indexl,-pic  -a -r -D$MM -I$MR/ascii/$MV/s/include'
   setenv LINK   'ld -A noallres -A alllooks -A allmarks -A marks,keyboa -A looks,keyboa -A sparse_vm -a -r'
   setenv LINKR   'ld -r'
   setenv STDLIB ''
   setenv DEST   '-W0,-b,'
breaksw
case rs6000:
   setenv F77 xlf
   setenv CC cc
   setenv OPTION_F77 "-c -O -I$MR/ascii/$MV/s/include  -qcharlen=1023 -qsource -NQ40000 -NT60000 -ND3200"
   setenv OPTION_CC  "-c -O  -DF77_NO_UNDER_SCORE -I$MR/ascii/$MV/s/include"
   setenv LINK  'xlf'
   setenv LINKR  'ld -r'
   setenv STDLIB  '-lX11 -lc'
   setenv DEST  '-o '
breaksw
case hp700:
   setenv F77 fort77
   setenv CC cc
   setenv OPTION_F77 "-c -O +B +Z   -I$MR/ascii/$MV/s/include"
   setenv OPTION_CC  "-c -O  +Z  -DF77_NO_UNDER_SCORE -I$MR/ascii/$MV/s/include -I/usr/include/X11R5"
   setenv LINK  'fort77 +FPVZOuiD'
   setenv LINKR  'ld -r'
   setenv STDLIB  '-L/usr/lib/X11R5 -lX11 -lm'
   setenv DEST  '-o '
breaksw
case silico:
   setenv F77 f77
   setenv CC cc
   setenv OPTION_F77 "-c -col72 -O3 -mips2 -Nl250 -I$MR/ascii/$MV/s/include"
   setenv OPTION_CC  "-c -O -D_SILICO_ -I$MR/ascii/$MV/s/include"
   setenv LINK  'f77 '
   setenv LINKR  'ld -r'
   setenv STDLIB  '-lsun -lX11'
   setenv DEST  '-o '
   unsetenv HOSTTYPE
breaksw
case ultrix:
   setenv F77 f77
   setenv CC cc
   setenv OPTION_F77 "-c -col72 -G 3  -I$MR/ascii/$MV/s/include"
   setenv OPTION_CC  "-c -G 3 -I$MR/ascii/$MV/s/include"
   setenv LINK  'f77 -G 3'
   setenv LINKR  'ld -r'
   setenv STDLIB  '-lX11'
   setenv DEST  '-o ' 
breaksw
case sun*:
   setenv F77 f77
   setenv CC cc
   setenv OPTION_F77 "-c -O -I$MR/ascii/$MV/s/include"
   setenv OPTION_CC  "-c -O -I$MR/ascii/$MV/s/include"
   setenv LINK  'f77 -Bstatic'
   setenv LINKR  'ld -r'
   setenv STDLIB  '-lX11'
   setenv DEST  '-o '
breaksw
case solaris:
   setenv F77 f77
   setenv CC cc
   setenv OPTION_F77 "-c  -O -ansi -i4 -temp=/tmp -I$MR/ascii/$MV/s/include"
   setenv OPTION_CC  "-c -O -I$MR/ascii/$MV/s/include"
   setenv LINK  'f77 -Bstatic'
   setenv LINKR  'ld -r'
   setenv STDLIB  '-L/usr/openwin/lib -lX11 -lnsl -lm -lc'
   setenv DEST  '-o '
breaksw
default:
endsw















