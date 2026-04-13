       SUBROUTINE TSDLC1(NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,
     +                   NDSDE,X,Y,SUR,LSUR,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  : CALCUL DU SECOND MEMBRE ELEMENTAIRE THERMIQUE
C   ---    INTERPOLATION LAGRANGE DEGRE 1 DLC1 SUR UN TRIANGLE DROIT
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
C   SUR : TABLEAUX CONTENANT LES DONNEES
C   LSUR : NOMBRE DE MOTS DE SUR .
C   SUR CONTIENT LES VALEURS DE F POUR CHAQUE CAS DE CHARGE :
C    SOIT F(1,1)....F(NDSM,1),F(1,2)....F(NDSM,2) POUR NDIM = 2.
C   NDSM  : NOMBRE DE CAS DE CHARGES
C   PARAMETRE RESULTAT :
C   -------------------
C   BE    : SECOND MEMBRE ELEMENTAIRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : THIERRY DUMONT /LAN LYON1/JANVIER 1991/
C  ....................................................................
      DIMENSION BE(NDSM,*),X(*),Y(*),NOTELF(*)
      DIMENSION SUR(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,DELTA,
     $        AM(3,3),DW(3,2),HMAX,G(3,3),SVITS(6),ZE(3,3),RESTE(973)
*
      NMMAST  = 3*NDSM
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI   = 2
         NTYTA   = 2
C         LARET   =  0   OPTIMISEUR
         LSUR    = 6+3*NDSM
         RETURN
      END IF
      IF ( INDICS .LE. 0 ) THEN
           IF( ABS(NOTELF(1)) .GE. 20 ) THEN
                LONG=2
                N=0
                DO 5 I=1,3
                   CALL SPUTTH('VITE',NDSDE,X(I),Y(I),N,LONG,SUR(2*I-1))
5               CONTINUE
                CALL SCOPY(6,SUR,1,SVITS,1)
           ENDIF
           CALL TXDLC1(X,Y,SUR)
      END IF
C
C    -- INTEGRATION AUX 3 SOMMETS (F(0,0)+F(1,0)+F(0,1))/6.  --
C    ---TERMES "CLASSIQUES"-----
C
      IF ( ABS(NOTELF(1)) .GE. 20 ) THEN
         DO 1 L=1,3
            XG = X(L)
            YG = Y(L)
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('SOUR',NDSDE,XG,YG,N,LONG,SUR(7+(L-1)*NDSM))
    1    CONTINUE
      END IF
      DO 6 N=1,NDSM
         N6=N+6
         DO 7 I=1,3
            BE(N,I) = SUR(N6+(I-1)*NDSM) * DELTA / 6.
    7    CONTINUE
6     CONTINUE
*
*  --TERMES UPWIND :
*
      CALL SSCAL(3*NDSM,HMAX,SUR(7),1)
      CALL AB1R(NDSM,3,3,SUR(7),G,BE)
*
      END
