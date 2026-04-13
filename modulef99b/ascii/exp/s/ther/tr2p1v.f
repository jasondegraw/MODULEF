      SUBROUTINE TR2P1V(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,ARET,LARET,NOREF,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR TYPE THERMIQUE
C   ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT COMPLEXE
C   PARAMETRE D ENTREE :
C   -------------------
C   NDIM   : DIMENSION DE L ESPACE
C   NOCAL  : 1 POUR LE PREMIER PASSAGE, 2 POUR LE DEUXIEME APPEL
C   NOTELM?  : >0 ISOTROPE
C            <0 ANISOTROPE
C   NMMAST : NOMBRE DE MOTS DE LA MATRICE DE RAIDEUR
C   NTYTA  : TYPE DE LA MATRICE
C   NINDI  : NOMBRE DE CES INDICES
C   NSTOC  : >0 MATRICE SYMETRIQUE
C            <0         NON SYMETRIQUE
C   X,Y    : COORDONNEES DES POINTS DE  L ELEMENT
C   SUR,ARET : TABLEAUX CONTENANT LES DONNEES
C   LSUR,LARET : LONGUEUR DE SUR ET ARET RESPECTIVEMENT
C   CAS NDIM = 2   TABLEAUX SUR : MATRICE DE CONDUCTIVITE
C                          ARET : COEFFICIENT D ECHANGE
C   NOREF  : TABLEAUX DES NUMEROS DE REFERENCES DES ARETES
C   PARAMETRE RESULTAT :
C   ------------------
C   AE     : MATRICE DE RAIDEUR STOCKEE DE FACON SYMETRIQUE DE HAUT EN
C            BAS ET DE GAUCHE A DROITE : 21 COEFFICIENTS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : NADIA LABED PARIS 6 1992             
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION AE(*),X(*),Y(*),NOREF(*),SUR(*),ARET(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              DELT1,DELT2,TH(6),NWW(1005)
C
      NSTOC   = 1
      NMMAST  = 21  
C
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 1
         LSUR    = 6
         LARET   = 2
         RETURN
      END IF
C
      IF ( INDICS .LE. 0 ) THEN
         X21 = X(2)-X(1)
         Y21 = Y(2)-Y(1)
         X31 = X(3)-X(1)
         Y31 = Y(3)-Y(1)
         X32 = X(3)-X(2)
         Y32 = Y(3)-Y(2)
         DELTA = X21*Y31 - X31*Y21
         INDICS = 1
      END IF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) ) / 3.
         YG     = ( Y(1) + Y(2) + Y(3) ) / 3.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 6
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SUR(1))
      END IF
C
      IF ( NOTELM(1) .LT. 0 ) THEN
C         --   CAS ANISOTROPE
         TH(1) = SUR(1)
         TH(2) = SUR(2)
         TH(3) = SUR(3)
         TH(4) = SUR(4)
         TH(5) = SUR(5)
         TH(6) = SUR(6)
         ALF1 = TH(1)/(2.*DELTA)
         ALF2 = TH(2)/(2.*DELTA)
         ALF3 = TH(3)/(2.*DELTA)
         ALF4 = TH(4)/(2.*DELTA)
         ALF5 = TH(5)/(2.*DELTA)
         ALF6 = TH(6)/(2.*DELTA)
      ELSE
C       --   CAS ISOTROPE  
         TH(1) = SUR(1) 
         TH(2) = SUR(2)
         ALF1 = TH(1)/(2.*DELTA)   
         ALF2 = TH(2)/(2.*DELTA)  
         ALF3 = 0.
         ALF4 = 0.
         ALF5 = ALF1 
         ALF6 = ALF2
      END IF
C
C    -----   CALCUL DE AE   -----
C
      AE(1) =  X32*X32*ALF5 + Y32*Y32*ALF1 - 2.*X32*Y32*ALF3
      AE(2) = -(X32*X32*ALF6 + Y32*Y32*ALF2 - 2.*X32*Y32*ALF4) 
      AE(3) = -X32*X32*ALF5 - Y32*Y32*ALF1 + 2.*X32*Y32*ALF3
      AE(4) = -Y31*Y32*ALF1 - X31*X32*ALF5 + (X31*Y32 + X32*Y31)*ALF3 
      AE(5) = -(-Y31*Y32*ALF2 - X31*X32*ALF6 + (X31*Y32 + X32*Y31)*ALF4)
      AE(6) =  Y31*Y31*ALF1 + X31*X31*ALF5 - 2.*X31*Y31*ALF3
      AE(7) = -(-Y31*Y32*ALF2 - X31*X32*ALF6 + (X31*Y32 + X32*Y31)*ALF4)
      AE(8) = -(-Y31*Y32*ALF1 - X31*X32*ALF5 + (X31*Y32 + X32*Y31)*ALF3)
      AE(9) = -(Y31*Y31*ALF2 + X31*X31*ALF6 - 2.*X31*Y31*ALF4)
      AE(10)= -(Y31*Y31*ALF1 + X31*X31*ALF5 - 2.*X31*Y31*ALF3)
      AE(11)=  Y21*Y32*ALF1 + X21*X32*ALF5 - (X21*Y32 + X32*Y21)*ALF3
      AE(12)= -(Y21*Y32*ALF2 + X21*X32*ALF6 - (X21*Y32 + X32*Y21)*ALF4)
      AE(13)= -Y21*Y31*ALF1 - X21*X31*ALF5 + (X21*Y31 + X31*Y21)*ALF3
      AE(14)= -(-Y21*Y31*ALF2 - X21*X31*ALF6 + (X21*Y31 + X31*Y21)*ALF4)
      AE(15)=  Y21*Y21*ALF1 + X21*X21*ALF5 - 2.*X21*Y21*ALF3
      AE(16)= -(Y21*Y32*ALF2 + X21*X32*ALF6 - (X21*Y32 + X32*Y21)*ALF4)
      AE(17)= -(Y21*Y32*ALF1 + X21*X32*ALF5 - (X21*Y32 + X32*Y21)*ALF3)
      AE(18)= -(-Y21*Y31*ALF2 - X21*X31*ALF6 + (X21*Y31 + X31*Y21)*ALF4)
      AE(19)= -(-Y21*Y31*ALF1 - X21*X31*ALF5 + (X21*Y31 + X31*Y21)*ALF3)
      AE(20)= -(Y21*Y21*ALF2 + X21*X21*ALF6 - 2.*X21*Y21*ALF4)
      AE(21)= -(Y21*Y21*ALF1 + X21*X21*ALF5 - 2.*X21*Y21*ALF3)
C
C    ----- SOMMATION AVEC LES CONTRIBUTIONS DES BORDS  -----
C
C    INTEGRATION EXACTE SUR LES COTES BAIGNES PAR LE FLUIDE
C
      IF( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
            XG     = ( X(1) + X(2) ) / 2.
            YG     = ( Y(1) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(1),XG,YG,N,LONG,ARET(1))
            CALL SPUTTH('ECHA',NOREF(1),XG,YG,N,LONG,ARET(2))
         END IF
         DELT1 = SQRT( X21*X21 + Y21*Y21 ) * ARET(1) / 3.
         DELT2 = SQRT( X21*X21 + Y21*Y21 ) * ARET(2) / 3. 
C
         AE(1) = AE(1) + DELT1
         AE(2) = AE(2) - DELT2
         AE(4) = AE(4) + DELT1 / 2. 
         AE(7) = AE(7) - DELT2 / 2.
         AE(3) = AE(3) - DELT1 
         AE(5) = AE(5) - DELT2 / 2.
         AE(8) = AE(8) - DELT1 / 2.
         AE(6) = AE(6) + DELT1
         AE(9) = AE(9) - DELT2 
         AE(10)= AE(10)- DELT1
      END IF
C
      IF( NOREF(2)  .GT. 0 ) THEN
         IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
            XG     = ( X(3) + X(2) ) / 2.
            YG     = ( Y(3) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARET(3))
            CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARET(4))
         END IF
         DELT1 = SQRT( X32*X32 + Y32*Y32 ) * ARET(3) / 3. 
         DELT2 = SQRT( X32*X32 + Y32*Y32 ) * ARET(4) / 3. 
C
         AE(6) = AE(6) + DELT1 
         AE(9) = AE(9) - DELT2 
         AE(13)= AE(13)+ DELT1 / 2. 
         AE(18)= AE(18)- DELT2 / 2. 
         AE(10)= AE(10)- DELT1
         AE(14)= AE(14)- DELT2 / 2.
         AE(19)= AE(19)- DELT1 / 2.
         AE(15)= AE(15)+ DELT1
         AE(20)= AE(20)- DELT2
         AE(21)= AE(21)- DELT1
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
            XG     = ( X(3) + X(1) ) / 2.
            YG     = ( Y(3) + Y(1) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARET(5))
            CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARET(6))
         END IF
         DELT1 = SQRT( X31*X31 + Y31*Y31 ) * ARET(5) / 3.  
         DELT2 = SQRT( X31*X31 + Y31*Y31 ) * ARET(6) / 3.  
C
         AE(1) = AE(1) + DELT1
         AE(2) = AE(2) - DELT2
         AE(11)= AE(11)+ DELT1 / 2.
         AE(16)= AE(16)- DELT2 / 2.
         AE(3) = AE(3) - DELT1 
         AE(12)= AE(12)- DELT2 / 2.
         AE(17)= AE(17)- DELT1 / 2.
         AE(15)= AE(15)+ DELT1
         AE(20)= AE(20)- DELT2
         AE(21)= AE(21)- DELT1
      END IF
      END
