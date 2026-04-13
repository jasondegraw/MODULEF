      SUBROUTINE TR2N1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,ARET,LARET,LTRAV,NOREF,AE,LVECT,
     +                  XAR,YAR,DELTA,DELT1,TH,INDICE)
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
      DIMENSION AE(LVECT,6),X(LVECT,3),Y(LVECT,3),NOREF(LVECT,3),
     +          SUR(LSUR,LVECT),ARET(1,LVECT,3),NOTELM(*),XAR(LVECT,4),
     +          YAR(LVECT,4),IP(3),DELTA(LVECT),DELT1(LVECT),TH(LVECT,3)
     +          ,INDICE(4,4)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,NWW(1020)
      COMMON/PAQUET/IPAQUE
      DATA IP /2,3,1/
C
      IPAQUE  = 1
      NSTOC   = 1
      NMMAST  = 6*LVECT
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA   = 2
         NINDI   = 2
         LSUR    = 3
         LARET   = 1
         LTRAV   = 13*LVECT
         RETURN
      END IF
C
      IF ( INDICS .LE. 0 ) THEN
         DO 1 I  = 1,3
         DO 1 LV = 1,LVECT
            XAR(LV,I) = X(LV,IP(I)) - X(LV,I)
            YAR(LV,I) = Y(LV,IP(I)) - Y(LV,I)
  1      CONTINUE
         DO 2 LV = 1,LVECT
            DELTA(LV) = XAR(LV,3)*YAR(LV,1) - XAR(LV,1)*YAR(LV,3)
  2      CONTINUE
         INDICS = 1
      END IF
C
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         DO 21 LV = 1,LVECT
            XAR(LV,4)     = ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.
            YAR(LV,4)     = ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.
  21     CONTINUE
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUVTH('COND',NDSDE,XAR(1,4),YAR(1,4),N,LONG,LVECT,SUR)
      END IF
C
      IF ( NOTELM(1) .LT. 0 ) THEN
C         --   CAS ANISOTROPE
         DO 22 LV = 1,LVECT
            TH(LV,1) = SUR(1,LV)/(2.*DELTA(LV))
            TH(LV,2) = SUR(2,LV)/(2.*DELTA(LV))
            TH(LV,3) = SUR(3,LV)/(2.*DELTA(LV))
  22     CONTINUE
      ELSE
C       --   CAS ISOTROPE
         DO 23 LV = 1,LVECT
            TH(LV,1) = SUR(1,LV)/(2.*DELTA(LV))
            TH(LV,2) = 0
            TH(LV,3) = SUR(1,LV)/(2.*DELTA(LV))
  23     CONTINUE
      END IF
C
C    -----   CALCUL DE AE   -----
C
      DO 24 LV = 1,LVECT
         AE(LV,1) = XAR(LV,2)*XAR(LV,2)*TH(LV,3) + YAR(LV,2)*YAR(LV,2)*
     +              TH(LV,1) - 2.*XAR(LV,2)*YAR(LV,2)*TH(LV,2)
         AE(LV,2) = YAR(LV,3)*YAR(LV,2)*TH(LV,1) + XAR(LV,3)*XAR(LV,2)*
     +              TH(LV,3) -(XAR(LV,3)*YAR(LV,2)+ XAR(LV,2)*YAR(LV,3))
     +              *TH(LV,2)
         AE(LV,3) = YAR(LV,3)*YAR(LV,3)*TH(LV,1) + XAR(LV,3)*XAR(LV,3)*
     +              TH(LV,3) - 2.*XAR(LV,3)*YAR(LV,3)*TH(LV,2)
         AE(LV,4) = YAR(LV,1)*YAR(LV,2)*TH(LV,1) + XAR(LV,1)*XAR(LV,2)*
     +              TH(LV,3)- (XAR(LV,1)*YAR(LV,2)+ XAR(LV,2)*YAR(LV,1))
     +              *TH(LV,2)
         AE(LV,5) = YAR(LV,1)*YAR(LV,3)*TH(LV,1) + XAR(LV,1)*XAR(LV,3)*
     +              TH(LV,3)- (XAR(LV,1)*YAR(LV,3) +XAR(LV,3)*YAR(LV,1))
     +              *TH(LV,2)
         AE(LV,6) = YAR(LV,1)*YAR(LV,1)*TH(LV,1) + XAR(LV,1)*XAR(LV,1)*
     +              TH(LV,3)- 2.*XAR(LV,1)*YAR(LV,1)*TH(LV,2)
  24  CONTINUE
C
C    ----- SOMMATION AVEC LES CONTRIBUTIONS DES BORDS  -----
C
C    INTEGRATION EXACTE SUR LES COTES BAIGNES PAR LE FLUIDE
C
      DO 3 LV = 1,LVECT
      DO 3 I = 1,3
         IF ( NOREF(LV,I) .GT. 0 ) THEN
            IF ( ABS(NOTELM(1+I)) .GE. 20 ) THEN
               XAR(LV,4) = ( X(LV,I) + X(LV,IP(I)) ) / 2.
               YAR(LV,4) = ( Y(LV,I) + Y(LV,IP(I)) ) / 2.
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(LV,I),XAR(LV,4),YAR(LV,4),N,
     +                     LONG,ARET(1,LV,I))
            END IF
              DELT1(LV) =SQRT(XAR(LV,I)**2+YAR(LV,I)**2)*ARET(1,LV,I)/3.
              AE(LV,I*(I+1)/2)         = AE(LV,I*(I+1)/2) + DELT1(LV)
              AE(LV,IP(I)*(IP(I)+1)/2) = AE(LV,IP(I)*(IP(I)+1)/2)
     +                                   + DELT1(LV)
              AE(LV,MAX(I,IP(I))*(MAX(I,IP(I))-1)/2+MIN(I,IP(I))) =
     +        AE(LV,MAX(I,IP(I))*(MAX(I,IP(I))-1)/2+MIN(I,IP(I))) +
     +        DELT1(LV)/2.
         END IF
 3    CONTINUE
      INDICE(2,1) = LVECT
      INDICE(2,2) = 6
      INDICE(2,4) = 2
      END
