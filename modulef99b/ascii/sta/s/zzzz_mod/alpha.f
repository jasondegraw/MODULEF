      REAL FUNCTION ALPHA(ICHOIX,SOL,COOR,BX,BY,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  ICHOIX     : CHOIX DE LA FONCTION
C               1 : VALEUR
C               2 : D / DX  3 : D / DY  4 : ABS ( GRAD )
C               5 : ALFA(.) * D / DX  6 : ' DY  7 : ' (4)
C  ICHOIX > 4   L UTILISATEUR DOIT DONNER  ALFA = FUNCTION ALPHA
C  COOR       : LES COORDONNEES DES 3 SOMMETS
C  SOL        : LA SOLUTION EN CES SOMMETS
C  BX,BY,B    : D(.)/DX D(.)/DY ET | GRAD(.) | DE LA FONCTION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION SOL(*),COOR(2,*)
  100 FORMAT(' ** ERREUR ALPHA: SUBROUTINE A PROGRAMMER PAR L'
     +  ,'''UTILISATEUR')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
      ALPHA=0.
      END
