      SUBROUTINE E72ELA(NOTEL,SUR,ELAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE D'ELASTICITE EN 2D
C   ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D ENTREE :
C   ---------------------
C   NOTEL  : NOTEL(1) > 1 MATERIAU ISOTROPE
C                       1 CONTRAINTES PLANES
C                       2 DEFORMATIONS PLANES
C                     < 0 MATERIAU ANISOTROPE
C   SUR    : TABLEAU CONTENANT LES DONNEES POUR LA MATRICE D ELASTICITE
C            CAS ISOTROPE   SUR(1) = MODULE DE YOUNG ( NOTEL(1) > 0 )
C                           SUR(2) = COEFFICIENT DE POISSON
C            CAS ANISOTROPE 6 VALEURS POUR SUR
C   PARAMETRE RESULTAT :
C   --------------------
C   ELAS   : E11,E12,E22,E13,E23,E33
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :    PL. GEORGE   INRIA 1984 .
C  ....................................................................
      DOUBLE PRECISION ELAS(*),SUR(*),UMENU,EY,ENU,C
      INTEGER NTYTA, IINFO, NBREMO
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      CALL AZEROD(1,1,6,ELAS)
C
      IF ( NOTEL .LT. 0 ) THEN
C  -----     CAS ANISOTROPE     -----
         CALL TRTATA(SUR,ELAS,6*NBREMO)
      ELSE IF ( NOTEL .EQ. 1 ) THEN
C  -----     CONTRAINTES PLANES     (ISOTROPE)     -----
         EY  = SUR(1)
         ENU = SUR(2)
         C   = EY / (1.D+00 - ENU*ENU)
         ELAS(1)  = C
         ELAS(2)  = C*ENU
         ELAS(3)  = C
         ELAS(6)  = C * (1.D+00 - ENU) / 2.D+00
      ELSE IF ( NOTEL .EQ. 2 ) THEN
C  -----       DEFORMATIONS PLANES (ISOTROPE)     -----
         EY  = SUR(1)
         ENU = SUR(2)
         UMENU = 1.D+00 - ENU
         C   = EY*UMENU
         C   = C /( (1.D+00 + ENU) * (1.D+00 - 2.D+00*ENU) )
         ELAS(1)  = C
         ELAS(2)  = ENU*C / UMENU
         ELAS(3)  = C
         ELAS(6)  = (C * (1.D+00 - 2.D+00*ENU) ) / (2.D+00*UMENU)
      END IF
      END
