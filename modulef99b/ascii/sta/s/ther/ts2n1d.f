      SUBROUTINE TS2N1D(NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SUR,LSUR,ARET,LARET,LTRAV,NOREF,NDSM,
     +                  BE,LVECT,XAR,YAR,DELTA,DELT1,INDICE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  : CALCUL DU SECOND MEMBRE ELEMENTAIRE THERMIQUE
C   ---    INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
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
C   PROGRAMMEUR : DANIELE LEROY  PL GEORGE   .INRIA.
C  ....................................................................
      DIMENSION BE(LVECT,NDSM,3),X(LVECT,3),Y(LVECT,3),SUR(NDSM,3,LVECT)
     +          ,ARET(NDSM,1,LVECT,3),XAR(LVECT,4),YAR(LVECT,4),IP(3) ,
     +          DELTA(LVECT),DELT1(LVECT),INDICE(4,4)
      INTEGER NOREF(LVECT,3),NOTELF(*)
      COMMON/THELA0/IN1,INDICS,IN2,IN3,NWW(1020)
      COMMON/PAQUET/IPAQUE
      DATA IP /2,3,1/
C
      IPAQUE  = 1
      NMMAST  = 3*NDSM*LVECT
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI   = 3
         NTYTA   = 2
         LARET   =  NDSM
         LSUR    = 3*NDSM
         LTRAV   = 10*LVECT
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
C    -- INTEGRATION AUX 3 SOMMETS (F(0,0)+F(1,0)+F(0,1))/6.  --
C
      IF ( ABS(NOTELF(1)) .GE. 20 ) THEN
         DO 11 L=1,3
            LONG   = NDSM
            N      = 0
            CALL SPUVTH('SOUR',NDSDE,X(1,L),Y(1,L),N,LONG,LVECT,
     +                  SUR(1,1,L))
   11    CONTINUE
      END IF
      DO 6 N=1,NDSM
         DO 5 I=1,3
         DO 5 LV = 1,LVECT
            BE(LV,N,I) = SUR(N,I,LV) * DELTA(LV) / 6.
    5    CONTINUE
    6 CONTINUE
C
C    -- INTEGRATION AUX 2 EXTREMITES DES COTES (F(0)+F(1))/2.  --
C
      DO 3 LV = 1,LVECT
      DO 3 I = 1,3
         IF( NOREF(LV,I) .GT. 0 ) THEN
            IF ( ABS(NOTELF(1+I)) .GE. 20 ) THEN
               XAR(LV,4) = ( X(LV,I) + X(LV,IP(I)) ) / 2.
               YAR(LV,4) = ( Y(LV,I) + Y(LV,IP(I)) ) / 2.
               LONG   = NDSM
               N      = 0
               CALL SPUVTH('FLUX',NOREF(LV,I),XAR(LV,4),YAR(LV,4),N,
     +                     LONG,1,ARET(1,1,LV,I))
            END IF
            DELT1(LV) = SQRT(XAR(LV,I)**2+YAR(LV,I)**2)/2.
            DO 8 N=1,NDSM
               BE(LV,N,I)     = BE(LV,N,I) + DELT1(LV)*ARET(N,1,LV,I)
               BE(LV,N,IP(I)) = BE(LV,N,IP(I))+DELT1(LV)*ARET(N,1,LV,I)
    8       CONTINUE
         END IF
 3    CONTINUE
      INDICE(3,1) = LVECT
      INDICE(3,2) = NDSM
      INDICE(3,3) = 3
      INDICE(3,4) = 3
      END
