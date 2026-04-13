# Environnent Csh
# Exemple sur HP/apollo INRIA
#
# affectation des variables de base :
setenv MM sun4
setenv MR /ig/produit/modulef
setenv MV sta  

# affectation des autres variables pour abreviation
setenv mb $MR/ascii/com.util
setenv ms $MR/ascii/sta/s
setenv mo $MR/$MM/$MV/lib

set path = ($path $MR/$MM/com.util $MR/ascii/com.util $MR/$MM/$MV/bin)

# affectation des variables pour les compilations et edition de liens
# Il est possible d'avoir des references non satisfaites lors de l'edition de lien
#           LINK   : commande d'edition de liens
#           LINKR  : commande d'edition de liens avec relocation de bits
#           STDLIB : bibliotheques a inclure lors de l'edition de lien
#           DEST   : option pour rediriger le fichier de sortie
setenv F77 f77
setenv CC cc
setenv OPTION_F77 "-c -W0,-overlap,dd,dc,-indexl,-pic,-idir,$MR/ascii/$MV/s/include"
setenv OPTION_CC  '-c -W0,-indexl,-pic'
setenv LINK   'ld -A noallres -A alllooks -A allmarks -a -r'
setenv LINKR   'ld -r'
setenv STDLIB ''
setenv DEST   '-o '

#Proposition de compilateurs et option de compilation sur d'autres machines
# Proposition de compilateurs pour certaines machines
#  - RS6000  : setenv F77 xlf           ;   setenv OPTION_F77 ''
#              setenv CC cc'            ;   setenv OPTION_CC  ''
#  - silicon : setenv F77 f77           ;   setenv OPTION_F77 '-c -G 3 -col77'
#              setenv CC cc             ;   setenv OPTION_CC  '-c -G 3' 
#  - sun     : setenv F77 f77           ;   setenv OPTION_F77 '-ansi -c -cg87 -i4'
#              setenv CC cc             ;   setenv OPTION_CC  '-c' 

# Definitions possibles de ces variables pour differentes machines
# RS6000   :  setenv LINK  'xlf -v'
#             setenv LINKR  'ld -r'
#             setenv STDLIB  '-lX11 -lXext'
#             setenv DEST  '-o'
# silicon  :  setenv LINK  'f77 -G 3'
#             setenv LINKR  'ld -r'
#             setenv STDLIB  '-lgl -lfgl -ldgl -lX11'
#             setenv DEST  '-o' 
# sun      :  setenv LINK  'f77 -Bstatic'
#        (ou)  setenv LINK  'f77 -Bdynamic'
#             setenv LINKR  'ld -r'
#             setenv STDLIB  '-lsuntool -lsunwindow -lpixrect -lX11'
#             setenv DEST  '-o'










