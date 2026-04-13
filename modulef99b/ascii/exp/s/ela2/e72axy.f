      SUBROUTINE E72AXY(NOTELM,SUR,ELAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. E72AXY
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CALCUL DE LA MATRICE D ELASTICITE ( 4*4 ) POUR UN
C  ---    PROBLEME AXISYMETRIQUE .
C  PARAMETRES D ENTREE :
C  -------------------
C  SUR    : LES DONNEES
C  NOTELM : OPTION DE TRAITEMENT DU MILIEU
C
C  PARAMETRE RESULTAT :
C  -------------------
C  ELAS   : LE RESULTAT
C ......................................................................
C
      DOUBLE PRECISION SUR(*),ELAS(*),D
      DIMENSION NOTELM(*)
C
C      MATERIAU HOMOGENE ISOTROPE
C      --------------------------
      IF ( NOTELM(1) .LE. 0 ) GO TO 1
      D        = SUR(1) / (1.D0 + SUR(2))
      ELAS(10) = D * 0.5D0
      D        = D / (1.D0 - 2.D0 * SUR(2))
      ELAS( 1) = D * ( 1.D0 - SUR(2))
      ELAS( 3) = ELAS(1)
      ELAS( 6) = ELAS(1)
      ELAS( 2) = D * SUR(2)
      ELAS( 4) = ELAS(2)
      ELAS( 5) = ELAS(2)
      ELAS( 7) = 0.D0
      ELAS( 8) = 0.D0
      ELAS( 9) = 0.D0
      RETURN
C
    1 CONTINUE
C
C      MATERIAU ANISOTROPE
C      -------------------
      DO 2 I=1,10
         ELAS(I) = SUR(I)
    2 CONTINUE
      END
