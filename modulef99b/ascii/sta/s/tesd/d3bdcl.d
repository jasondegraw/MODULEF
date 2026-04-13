!WA=1
!WD=2
!TETAYA=3.14
!C=1
 T3MAIL                               $ NOM DU FICHIER
     1                                 $     ET NIVEAU DE LA SD MAIL
 T3BDCL                               $ NOM DU FICHIER
     1                                 $     ET NIVEAU DE LA SD BDCL
     0                                 $ NTBDCL
     2     3     5                     $ ICONST  NBFR  NTYP
     1     1  VN                       $ REF     DL    MNEMO
     1     1  ROTX                     $ REF     DL    MNEMO
     1     1  ROTY                     $ REF     DL    MNEMO
     1                                 $ 1 SI FONCTIONS INTERPRETEES
 T3COOR                               $ NOM DU FICHIER
     1                                 $     ET NIVEAU DE LA SD COOR
     0                                 $ 1 SI SD COOR DES NOEUDS
     3              $ NOMBRE DE FONCTIONS
 VALCLD01(X,Y,Z)=
       .5*(WD+WA)+.5*(WD-WA)*Y/C-TETAYA*X;
 VALCLD02(X,Y,Z)=
       .5/C*(WD-WA);
 VALCLD03(X,Y,Z)=
       TETAYA;
FIN
     0                                 $ 1 SI SD NDL1
     0                                 $ 1 SI CL EN RL
 
 
 
