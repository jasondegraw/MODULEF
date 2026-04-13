      SUBROUTINE V72ELA(NOTEL,SUR,ELAS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE DES COEF. VISCOELASTIQUES EN 2D 
C               (COMPLEXE)
C   ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D ENTREE :
C   ---------------------
C   NOTEL  : NOTEL(1) > 1 MATERIAU VISCO-ELAS ISOTROPE
C                       1 CONTRAINTES PLANES
C                       2 DEFORMATIONS PLANES
C                     < 0 MATERIAU ANISOTROPE
C   SUR    : TABLEAU CONTENANT LES DONNEES POUR LA MATRICE D ELASTICITE
C            CAS ISOTROPE  ( NOTEL(1) > 0 )
C                         SUR(1) = PARTIE REELLE MODULE DE YOUNG
C                         SUR(2) = PARTIE IMAGINAIRE MODULE YOUNG
C                         SUR(3) = PARTIE REELLE COEFFICIENT DE POISSON
C                         SUR(4) = PARTIE IMAGI. COEFFICIENT DE POISSON
C            CAS ANISOTROPE 12 VALEURS POUR SUR
C   PARAMETRE RESULTAT :
C   --------------------
C   ELAS   : E11,EI11,E12,EI12,E22,EI22,E13,EI13,E23,EI23,E33,EI33  
C            E..  REPRESENTE LA PARTIE REELLE DU COEFFICIENT ELASTIQUE
C            EI.. REPRESENTE LA PARTIE IMAGINAIRE DU COEF. ELASTIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :    NADIA LABED PARIS 6 1992
C  ....................................................................
      DOUBLE PRECISION ELAS(*),SUR(*)
      DOUBLE COMPLEX EY,ENU,UMENU,C,T,V
C
      CALL AZEROD(1,1,12,ELAS)
C
      IF ( NOTEL .LT. 0 ) THEN
C  -----     CAS ANISOTROPE     -----
         NTYTA  = IINFO('REEL2')
         CALL TYPMOT(NTYTA,NBREMO)
         LSUR = 12*NBREMO
         CALL TRTATA(SUR,ELAS,LSUR)
C
      ELSE IF ( NOTEL .EQ. 1 ) THEN
C  -----     CONTRAINTES PLANES     (ISOTROPE)     -----
         EY  = DCMPLX(SUR(1),SUR(2))
         ENU = DCMPLX(SUR(3) ,SUR(4))
C
         C   = EY / (1.D+00 - ENU*ENU)
C
         ELAS(1)  = DBLE(C) 
         ELAS(2)  = DIMAG(C)
C
         T = C*ENU
C
         ELAS(3)  = DBLE(T)
         ELAS(4)  = DIMAG(T)
C
         ELAS(5)  = DBLE(C) 
         ELAS(6)  = DIMAG(C)
C
         V =  C * (1.D+00 - ENU) / 2.D+00
C
         ELAS(11) = DBLE(V)
         ELAS(12) = DIMAG(V)
C
      ELSE IF ( NOTEL .EQ. 2 ) THEN
C  -----       DEFORMATIONS PLANES (ISOTROPE)     -----   
C
         EY   = DCMPLX(SUR(1),SUR(2)) 
         ENU  = DCMPLX(SUR(3),SUR(4))
         UMENU = 1.D+00 - ENU 
         C   = EY*UMENU 
         C   = C /( (1.D+00 + ENU) * (1.D+00 - 2.D+00*ENU) ) 
C
         ELAS(1)  = DBLE(C) 
         ELAS(2)  = DIMAG(C)
C
         T = ENU*C / UMENU   
C
         ELAS(3)  = DBLE(T)
         ELAS(4)  = DIMAG(T)
C
         ELAS(5)  = DBLE(C) 
         ELAS(6)  = DIMAG(C)
C
         V = (C * (1.D+00 - 2.D+00*ENU) ) / (2.D+00*UMENU)
C
         ELAS(11) = DBLE(V)
         ELAS(12) = DIMAG(V)
      END IF
      END
