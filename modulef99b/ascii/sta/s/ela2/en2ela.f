      SUBROUTINE EN2ELA(NOTEL,SUR,ELAS,LVECT)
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
C   LVECT  : 
C
C   TABLEAUX DE TRAVAIL :
C   ---------------------
C   C, UMENU :
C
C   PARAMETRE RESULTAT :
C   --------------------
C   ELAS   : E11,E12,E22,E13,E23,E33
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :    PL. GEORGE   INRIA 1984 .
C  ....................................................................
      DOUBLE PRECISION ELAS(6,LVECT),SUR(6,LVECT)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      CALL AZEROD(1,1,6*LVECT,ELAS)
C
      IF ( NOTEL .LT. 0 ) THEN
C  -----     CAS ANISOTROPE     -----
         CALL TRTATA(SUR,ELAS,6*NBREMO*LVECT)
      ELSE IF ( NOTEL .EQ. 1 ) THEN
C  -----     CONTRAINTES PLANES     (ISOTROPE)     -----
         DO 10 LV = 1,LVECT
            ELAS(1,LV)  =  SUR(1,LV) / (1. - SUR(2,LV)*SUR(2,LV))
            ELAS(2,LV)  = (SUR(1,LV) / (1. - SUR(2,LV)*SUR(2,LV)))
     &                   * SUR(2,LV)
            ELAS(3,LV)  =  SUR(1,LV) / (1. - SUR(2,LV)*SUR(2,LV))
            ELAS(6,LV)  = (SUR(1,LV) / (1. - SUR(2,LV)*SUR(2,LV)))
     &                   * (1. - SUR(2,LV)) / 2.
   10   CONTINUE
      ELSE IF ( NOTEL .EQ. 2 ) THEN
C  -----       DEFORMATIONS PLANES (ISOTROPE)     -----
         DO 15 LV = 1,LVECT
            ELAS(1,LV)  = SUR(1,LV) * (1. - SUR(2,LV)) / 
     +           ( (1. + SUR(2,LV)) * (1. - 2.*SUR(2,LV)) )
            ELAS(2,LV)  = (SUR(1,LV) * (1. - SUR(2,LV)) / 
     +           ( (1. + SUR(2,LV)) * (1. - 2.*SUR(2,LV)) ))*SUR(2,LV) 
     +           / (1. - SUR(2,LV))
            ELAS(3,LV)  = SUR(1,LV) * (1. - SUR(2,LV)) / 
     +           ( (1. + SUR(2,LV)) * (1. - 2.*SUR(2,LV)) )
            ELAS(6,LV)  = ( (SUR(1,LV) * (1. - SUR(2,LV)) / 
     +           ( (1. + SUR(2,LV)) * (1. - 2.*SUR(2,LV)) )) 
     +           * (1. - 2.*SUR(2,LV)) ) / (2. * (1. - SUR(2,LV)))
   15   CONTINUE
      END IF
      END
