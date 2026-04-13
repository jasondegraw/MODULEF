      SUBROUTINE E43DED(VOL,NOTEL,DED)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. E43DED
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CET UTILITAIRE CALCULE EN ELASTICITE TRIDIM :
C  ---     T D * E * D OU D EST LA MATRICE DES DEFORMATION
C                         E EST LA MATRICE D ELASTICITE
C  UTILISE DANS LE CALCUL DES RIGIDITES ELEMENTAIRES
C  PARAMETRES D ENTREE  :
C  -------------------
C   NOTEL   : CODE D ISOTROPIE: -2   ANISOTROPE
C                               -102 ANISOTROPE AVEC PERTES
C                               -1   ORTHOTROPE
C                               -101 ORTHOTROPE AVEC PERTES
C                               1    ISOTROPE
C                               101  ISOTROPE AVEC PERTES
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES
C
C  PARAMETRE DE SORTIE  :
C  --------------------
C   DED     : LE RESULTAT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA NOVEMBRE 1982
C                 TECHSONIC    1994     TEL : 93 74 94 71 
C ...................................................................
      DOUBLE PRECISION VOL(*),DED(*)
      DIMENSION NOTEL(*)
C
      IF ( ABS(NOTEL(1)).LT.100) THEN
         NOTE = NOTEL(1) + 3
      ELSE IF ( NOTEL(1).LT.0) THEN
         NOTE = NOTEL(1) +3 +100
      ELSE IF ( NOTEL(1).GT.0) THEN
         NOTE = NOTEL(1) +3 -100
      END IF
      GO TO (1,2,3,3),NOTE
C
C  -----  CAS ANISOTROPE ( GENERAL)  -----
C
    1 CONTINUE
      DED(  1) = VOL(1)
      DED(  2) = VOL(7)
      DED(  3) = VOL(16)
      DED(  4) = VOL(7)
      DED(  5) = VOL(10)
      DED(  6) = VOL(19)
      DED(  7) = VOL(16)
      DED(  8) = VOL(19)
      DED(  9) = VOL(21)
C
      DED( 10) = VOL(7)
      DED( 11) = VOL(10)
      DED( 12) = VOL(19)
      DED( 13) = VOL(2)
      DED( 14) = VOL(8)
      DED( 15) = VOL(17)
      DED( 16) = VOL(11)
      DED( 17) = VOL(14)
      DED( 18) = VOL(20)
C
      DED( 19) = VOL(10)
      DED( 20) = VOL(8)
      DED( 21) = VOL(14)
      DED( 22) = VOL(8)
      DED( 23) = VOL(3)
      DED( 24) = VOL(12)
      DED( 25) = VOL(14)
      DED( 26) = VOL(12)
      DED( 27) = VOL(15)
C
      DED( 28) = VOL(16)
      DED( 29) = VOL(19)
      DED( 30) = VOL(21)
      DED( 31) = VOL(11)
      DED( 32) = VOL(14)
      DED( 33) = VOL(20)
      DED( 34) = VOL(4)
      DED( 35) = VOL(9)
      DED( 36) = VOL(18)
C
      DED( 37) = VOL(19)
      DED( 38) = VOL(17)
      DED( 39) = VOL(20)
      DED( 40) = VOL(14)
      DED( 41) = VOL(12)
      DED( 42) = VOL(15)
      DED( 43) = VOL(9)
      DED( 44) = VOL(5)
      DED( 45) = VOL(13)
C
      DED( 46) = VOL(21)
      DED( 47) = VOL(20)
      DED( 48) = VOL(18)
      DED( 49) = VOL(20)
      DED( 50) = VOL(15)
      DED( 51) = VOL(13)
      DED( 52) = VOL(18)
      DED( 53) = VOL(13)
      DED( 54) = VOL(6)
C
      RETURN
C
C -----  CAS ANISOTROPE (ORTHOTROPE )  -----
C
    2 CONTINUE
      DED(  1) = VOL(1)
      DED(  2) = VOL(7)
      DED(  3) = VOL(9)
      DED(  4) = VOL(2)
      DED(  5) = VOL(7)
      DED(  6) = 0.D0
      DED(  7) = VOL(7)
      DED(  8) = VOL(3)
      DED(  9) = VOL(8)
      DED( 10) = VOL(4)
      DED( 11) = 0.D0
      DED( 12) = VOL(9)
      DED( 13) = 0.D0
      DED( 14) = VOL(5)
      DED( 15) = VOL(8)
      DED( 16) = VOL(9)
      DED( 17) = VOL(8)
      DED( 18) = VOL(6)
      RETURN
C
C  -----  CAS ISOTROPE  -----
C
    3 CONTINUE
      DED(  1) = VOL(1)*(1.D0-VOL(2))/((1.D0+VOL(2))*
     +             (1.D0-2.D0*VOL(2)))
      DED(  2) = VOL(1)/(2.D0*(1.D0+VOL(2)))
      DED(  3) = DED(  2)
      DED(  4) = VOL(1)*VOL(2)/((1.D0+VOL(2))*(1.D0-2.D0*VOL(2)))
      DED(  5) = DED(  2)
      DED(  6) = 0.D0
      DED(  7) = DED(  2)
      DED(  8) = DED(  1)
      DED(  9) = DED(  2)
      DED( 10) = DED(  4)
      DED( 11) = 0.D0
      DED( 12) = DED(  2)
      DED( 13) = 0.D0
      DED( 14) = DED(  4)
      DED( 15) = DED(  2)
      DED( 16) = DED(  2)
      DED( 17) = DED(  2)
      DED( 18) = DED(  1)
      END
