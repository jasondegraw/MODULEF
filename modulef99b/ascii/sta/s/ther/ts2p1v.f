        SUBROUTINE TS2P1V(NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                   NDSDE,X,Y,SUR,LSUR,ARET,LARET,NOREF,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  : CALCUL DU SECOND MEMBRE ELEMENTAIRE TYPE THERMIQUE
C   ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT COMPLEXE
C   PARAMETRE D'ENTREE :
C   ------------------
C   NOCAL  : 1 POUR LE PREMIER PASSAGE, 2 POUR LE DEUXIEME APPEL
C   NOTELF : > 0 ISOTROPE , < 0 ANISOTROPE
C   NMMAST : NOMBRE DE MOTS DU SECOND MEMBRE
C   NTYTA  : TYPE DU TABLEAU
C   NINDI  : NOMBRE DE CES INDICES
C   NSTOC  : -1  TABLEAU NON SYMETRIQUE
C   X,Y    : COORDONNEES DES POINTS DE  L'ELEMENT
C   NOREF  : TABLEAU DES NUMEROS DES FRONTIERES
C   SUR,ARET : TABLEAUX CONTENANT LES DONNEES
C   LSUR,LARET : NOMBRE DE MOTS DE SUR ET ARET
C   SUR CONTIENT LES VALEURS DE F POUR CHAQUE CAS DE CHARGE :
C    SOIT F(1,1)....F(NDSM,1),F(1,2)....F(NDSM,2) POUR NDIM = 2.
C   ARET CONTIENT DE LA MEME FACON LES SECONDS MEMBRES SUR LA FRONTIERE
C   NDSM  : NOMBRE DE CAS DE CHARGES
C   PARAMETRE RESULTAT :
C   -------------------
C   BE    : SECOND MEMBRE ELEMENTAIRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : NADIA LABED PARIS 6 1992
C  ....................................................................
      DIMENSION BE(NDSM,*),X(*),Y(*),SUR(NDSM,*),ARET(NDSM,*)
      INTEGER NOREF(*),NOTELF(*)
      COMMON/THELA0/IN1,INDICS,IN2,IN3,X21,Y21,X31,Y31,X32,Y32,DELTA,
     +              NWW(1013)
C
      NMMAST  = 6*NDSM
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI   = 2
         NTYTA   = 2
         LARET   = 2*NDSM
         LSUR    = 6*NDSM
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
         DELTA = (X21*Y31 - X31*Y21)
         INDICS = 1
      END IF
C
C    -- INTEGRATION AUX 3 SOMMETS (F(0,0)+F(1,0)+F(0,1))/6.  --
C
      IF ( ABS(NOTELF(1)) .GE. 20 ) THEN
         DO 1 L=1,6
            XG = X(L)
            YG = Y(L)
            LONG   = 2*NDSM
            N      = 0
            CALL SPUTTH('SOUR',NDSDE,XG,YG,N,LONG,SUR(1,L))
    1    CONTINUE
      END IF
      DO 6 N=1,NDSM
         DO 5 I=1,6
            BE(N,I) = ((-1.)**(I+1))*SUR(N,I) * DELTA / 6.
    5    CONTINUE
    6 CONTINUE
C
C    -- INTEGRATION AUX 2 EXTREMITES DES COTES (F(0)+F(1))/2.  --
C
      IF( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELF(2)) .GE. 20 ) THEN
            XG     = ( X(1) + X(2) ) / 2.
            YG     = ( Y(1) + Y(2) ) / 2.
            LONG   = 2*NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(1),XG,YG,N,LONG,ARET(1,1))
         END IF
         DELT1 =SQRT( X21*X21 + Y21*Y21 ) / 2.
         DO 8 N=1,NDSM
            DELT2   = DELT1 * ARET(N,1) 
            DELT3   = DELT1 * ARET(N,2)
            BE(N,1) = BE(N,1) + DELT2
            BE(N,2) = BE(N,2) - DELT3
            BE(N,3) = BE(N,3) + DELT2 
            BE(N,4) = BE(N,4) - DELT3
    8    CONTINUE
      END IF
C
      IF( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELF(3)) .GE. 20 ) THEN
            XG     = ( X(3) + X(2) ) / 2.
            YG     = ( Y(3) + Y(2) ) / 2.
            LONG   = 2*NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(2),XG,YG,N,LONG,ARET(1,3))
         END IF
         DELT1 = SQRT( X32*X32 + Y32*Y32 ) / 2.
         DO 11 N=1,NDSM
            DELT2   = DELT1 * ARET(N,3)  
            DELT3   = DELT1 * ARET(N,4)
            BE(N,3) = BE(N,3) + DELT2
            BE(N,4) = BE(N,4) - DELT3
            BE(N,5) = BE(N,5) + DELT2
            BE(N,6) = BE(N,6) - DELT3
   11    CONTINUE
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELF(4)) .GE. 20 ) THEN
            XG     = ( X(3) + X(1) ) / 2.
            YG     = ( Y(3) + Y(1) ) / 2.
            LONG   = 2*NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(3),XG,YG,N,LONG,ARET(1,5))
         END IF
         DELT1 = SQRT( X31*X31 + Y31*Y31 ) / 2.
         DO 14 N=1,NDSM
            DELT2   = DELT1 * ARET(N,5)
            DELT3   = DELT1 * ARET(N,6)
            BE(N,1) = BE(N,1) + DELT2 
            BE(N,2) = BE(N,2) - DELT3
            BE(N,5) = BE(N,5) + DELT2
            BE(N,6) = BE(N,6) - DELT3
   14    CONTINUE
      END IF
      END
