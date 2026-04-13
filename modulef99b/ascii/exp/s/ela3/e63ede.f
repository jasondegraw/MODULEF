      SUBROUTINE E63EDE(VOL,NOTEL,NOPTIO,ED,EE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. E63EDE
C                  ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : CET UTILITAIRE CALCULE EN ELASTICITE TRIDIM :
C             E * D : D MATRICE DE DEFORMATION
C                     E MATRICE D ELASTICITE
C             EE    : TABLEAU POUR LA CONTRIBUTION THERMIQUE
C  UTILISE PAR LES PROGRAMMES ELEMENTAIRES DE CONTRAINTES
C  PARAMETRES D ENTREE  :
C  -------------------
C   VOL     : TABLEAU DES DONNEES PHYSIQUES VOLUMIQUES (EIJ )
C   NOTEL   : CODE D ISOTROPIE : -2   ANISOTROPE
C                                -102 ANISOTROPE AVEC PERTES
C                                -1   ORTHOTROPE
C                                -101 ORTHOTROPE AVEC PERTES
C                                 1   ISOTROPE
C                                 101 ISOTROPE AVEC PERTES
C   NOPTIO  : DESCRIPTION DU CAS ENVISAGE
C             0  : CONTRAINTES ELASTIQUES SEULEMENT
C             1  : NON UTILISE
C             2  : CONTRAINTES ELASTIQUES + THERMIQUES
C             3  : CONTRAINTES ELASTIQUES + THERMIQUES + INITIALES
C             4  : CONTRAINTES ELASTIQUES + INITIALES
C  PARAMETRE DE SORTIE  :
C  --------------------
C  ED   ET  EE  : LE RESULTAT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE INRIA NOV 1982
C ...................................................................
C  ..................................................................
      DOUBLE PRECISION VOL(*),ED(*),EE(*)
      DIMENSION NOTEL(*)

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
      ED(  1) = VOL(1)
      ED(  2) = VOL(2)
      ED(  3) = VOL(4)
      ED(  4) = VOL(7)
      ED(  5) = VOL(8)
      ED(  6) = VOL(9)
      ED(  7) = VOL(16)
      ED(  8) = VOL(17)
      ED(  9) = VOL(18)
C
      ED( 10) = VOL(7)
      ED( 11) = VOL(11)
      ED( 12) = VOL(16)
      ED( 13) = VOL(10)
      ED( 14) = VOL(14)
      ED( 15) = VOL(19)
      ED( 16) = VOL(19)
      ED( 17) = VOL(20)
      ED( 18) = VOL(21)
C
      ED( 19) = VOL(7)
      ED( 20) = VOL(8)
      ED( 21) = VOL(9)
      ED( 22) = VOL(2)
      ED( 23) = VOL(3)
      ED( 24) = VOL(5)
      ED( 25) = VOL(11)
      ED( 26) = VOL(12)
      ED( 27) = VOL(13)
C
      ED( 28) = VOL(10)
      ED( 29) = VOL(14)
      ED( 30) = VOL(19)
      ED( 31) = VOL(8)
      ED( 32) = VOL(12)
      ED( 33) = VOL(17)
      ED( 34) = VOL(14)
      ED( 35) = VOL(15)
      ED( 36) = VOL(20)
C
      ED( 37) = VOL(16)
      ED( 38) = VOL(17)
      ED( 39) = VOL(18)
      ED( 40) = VOL(11)
      ED( 41) = VOL(12)
      ED( 42) = VOL(13)
      ED( 43) = VOL(4)
      ED( 44) = VOL(5)
      ED( 45) = VOL(6)
C
      ED( 46) = VOL(19)
      ED( 47) = VOL(20)
      ED( 48) = VOL(21)
      ED( 49) = VOL(14)
      ED( 50) = VOL(15)
      ED( 51) = VOL(20)
      ED( 52) = VOL(9)
      ED( 53) = VOL(13)
      ED( 54) = VOL(18)
C
      IF (NOPTIO .EQ. 0 .OR. NOPTIO .EQ. 4) RETURN
      EE( 1) = VOL(1) + VOL(2) + VOL(4)
      EE( 2) = VOL(2) + VOL(3) + VOL(5)
      EE( 3) = VOL(4) + VOL(5) + VOL(6)
      EE( 4) = VOL( 7) + VOL( 8) + VOL( 9)
      EE( 5) = VOL(11) + VOL(12) + VOL(13)
      EE( 6) = VOL(16) + VOL(17) + VOL(18)
      RETURN
C
C  -----  CAS ANISOTROPE (ORTHOTROPE )  -----
C
    2 CONTINUE
      ED(  1) = VOL(1)
      ED(  2) = VOL(2)
      ED(  3) = VOL(4)
      ED(  4) = VOL(7)
      ED(  5) = 0.D0
      ED(  6) = VOL(9)
      ED(  7) = VOL(2)
      ED(  8) = VOL(3)
      ED(  9) = VOL(5)
      ED( 10) = VOL(7)
      ED( 11) = VOL(8)
      ED( 12) = 0.D0
      ED( 13) = VOL(4)
      ED( 14) = VOL(5)
      ED( 15) = VOL(6)
      ED( 16) = 0.D0
      ED( 17) = VOL(8)
      ED( 18) = VOL(9)
      IF (NOPTIO .EQ. 0 .OR. NOPTIO .EQ. 4) RETURN
      EE( 1) = VOL(1) + VOL(2) + VOL(4)
      EE( 2) = VOL(2) + VOL(3) + VOL(5)
      EE( 3) = VOL(4) + VOL(5) + VOL(6)
      EE( 4) = 0.D0
      EE( 5) = 0.D0
      EE( 6) = 0.D0
      RETURN
C
C  -----  CAS ISOTROPE  -----
C
    3 CONTINUE
      ED(  1) = VOL(1)*(1.D0-VOL(2))/((1.D0+VOL(2))*
     +             (1.D0-2.D0*VOL(2)))
      ED(  2) = VOL(1)*VOL(2)/((1.D0+VOL(2))*(1.D0-2.D0*VOL(2)))
      ED(  3) = ED(  2)
      ED(  4) = VOL(1)/(2.D0*(1.D0+VOL(2)))
      ED(  5) = 0.D0
      ED(  6) = ED(  4)
      ED(  7) = ED(  2)
      ED(  8) = ED(  1)
      ED(  9) = ED(  2)
      ED( 10) = ED(  4)
      ED( 11) = ED(  4)
      ED( 12) = 0.D0
      ED( 13) = ED(  2)
      ED( 14) = ED(  2)
      ED( 15) = ED(  1)
      ED( 16) = 0.D0
      ED( 17) = ED(  4)
      ED( 18) = ED(  4)
      IF (NOPTIO .EQ. 0 .OR. NOPTIO .EQ. 4) RETURN
      EE( 1) = 3.D0 * ED(2) + 2.D0 * ED(4)
      EE( 2) = EE( 1)
      EE( 3) = EE( 1)
      EE( 4) = 0.D0
      EE( 5) = 0.D0
      EE( 6) = 0.D0
      END
