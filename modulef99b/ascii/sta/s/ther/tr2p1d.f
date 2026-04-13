      SUBROUTINE TR2P1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,ARET,LARET,NOREF,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C   ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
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
C            BAS ET DE GAUCHE A DROITE : 6 COEFFICIENTS
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY  PL GEORGE  . INRIA .  DECEMBRE 1979
C  ....................................................................
      DIMENSION AE(*),X(*),Y(*),NOREF(*),SUR(*),ARET(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              DELT1,TH(3),NWW(1009)
C
      NSTOC   = 1
      NMMAST  = 6
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 1
         LSUR    = 3
         LARET   = 1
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
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SUR(1))
      END IF
C
      IF ( NOTELM(1) .LT. 0 ) THEN
C         --   CAS ANISOTROPE
         TH(1) = SUR(1)
         TH(2) = SUR(2)
         TH(3) = SUR(3)
         ALF1 = TH(1)/(2.*DELTA)
         ALF2 = TH(2)/(2.*DELTA)
         ALF3 = TH(3)/(2.*DELTA)
      ELSE
C       --   CAS ISOTROPE
         TH(1) = SUR(1)
         ALF1 = TH(1)/(2.*DELTA)
         ALF2 = 0.
         ALF3 = ALF1
      END IF
C
C    -----   CALCUL DE AE   -----
C
      AE(1) =  X32*X32*ALF3 + Y32*Y32*ALF1 - 2.*X32*Y32*ALF2
      AE(2) = -Y31*Y32*ALF1 - X31*X32*ALF3 + (X31*Y32 + X32*Y31)*ALF2
      AE(3) =  Y31*Y31*ALF1 + X31*X31*ALF3 - 2.*X31*Y31*ALF2
      AE(4) =  Y21*Y32*ALF1 + X21*X32*ALF3 - (X21*Y32 + X32*Y21)*ALF2
      AE(5) = -Y21*Y31*ALF1 - X21*X31*ALF3 + (X21*Y31 + X31*Y21)*ALF2
      AE(6) =  Y21*Y21*ALF1 + X21*X21*ALF3 - 2.*X21*Y21*ALF2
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
         END IF
         DELT1 = SQRT( X21*X21 + Y21*Y21 ) * ARET(1) / 3.
         AE(1) = AE(1) + DELT1
         AE(2) = AE(2) + DELT1 / 2.
         AE(3) = AE(3) + DELT1
      END IF
C
      IF( NOREF(2)  .GT. 0 ) THEN
         IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
            XG     = ( X(3) + X(2) ) / 2.
            YG     = ( Y(3) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARET(2))
         END IF
         DELT1 = SQRT( X32*X32 + Y32*Y32 ) * ARET(2) / 3.
         AE(3) = AE(3) + DELT1
         AE(5) = AE(5) + DELT1 / 2.
         AE(6) = AE(6) + DELT1
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
            XG     = ( X(3) + X(1) ) / 2.
            YG     = ( Y(3) + Y(1) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARET(3))
         END IF
         DELT1 = SQRT( X31*X31 + Y31*Y31 ) * ARET(3) / 3.
         AE(1) = AE(1) + DELT1
         AE(4) = AE(4) + DELT1 / 2.
         AE(6) = AE(6) + DELT1
      END IF
      END
