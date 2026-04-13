      SUBROUTINE TS2P2D(NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SURFAC,LSURFA,ARETE,LARETE,NOREF,NDSM,BE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES (THERMIQUE)
C   ---   INTERPOLATION DE LAGRANGE P2 SUR UN TRIANGLE DROIT
C   PARAMETRES D'ENTREE : VOIR TS2P1D
C   -------------------
C   PARAMETRE RESULTAT :
C   ------------------
C   BE     : BE(NDSM,6) LES NDSM SECONDS MEMBRES ELEMENTAIRES
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR: A.PERRONNET LAN189 ET IRIA PARIS OCTOBRE 1978
C   ....................................................................
      REAL X(*),Y(*)
      DIMENSION SURFAC(NDSM,*),BE(NDSM,*),ARETE(NDSM,*)
      INTEGER NOTELF(*),NOREF(*)
      COMMON/THELA0/I,INDICS,INDICL,K,L,X21,Y21,X31,Y31,DELTA,C1,C2,C3,
     +        G1,G2,G4,DELTA1,DELTA2,DELTA3,DELT11,G,DELT12,NMMMM(1002)
C
      NMMAST = 6*NDSM
      NSTOC  = -1
C
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 2
         NTYTA  = 2
         LSURFA = 3*NDSM
         LARETE = NDSM
         RETURN
      END IF
C
      IF ( INDICS .LE. 0 ) THEN
         X21=X(2)-X(1)
         X31=X(3)-X(1)
         Y21=Y(2)-Y(1)
         Y31=Y(3)-Y(1)
         DELTA =X21*Y31-X31*Y21
         INDICS=1
      END IF
C
C     -- CONTRIBUTION DE LA SURFACE DU TRIANGLE
C
      DELT11 = DELTA/6.
      IF ( ABS(NOTELF(1)) .GE. 20 ) THEN
         DO 1 L=1,3
            LP1 = L + 1
            IF ( L .EQ. 3 ) LP1 = 1
            XG = ( X(L) + X(LP1) ) / 2.
            YG = ( Y(L) + Y(LP1) ) / 2.
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('SOUR',NDSDE,XG,YG,N,LONG,SURFAC(1,L))
    1    CONTINUE
      END IF
      DO 3 K=1,3
         DO 2 L=1,NDSM
            BE(L,K)=0.
            BE(L,K+3)=DELT11*SURFAC(L,K)
    2    CONTINUE
    3 CONTINUE
C
C     -- CONTRIBUTION DES ARETES
C
      INDICL = 1
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELF(2)) .GE. 20 ) THEN
            XG     = ( X(1) + X(2) ) / 2.
            YG     = ( Y(1) + Y(2) ) / 2.
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(1),XG,YG,N,LONG,ARETE(1,1))
         END IF
         DELTA1=SQRT(X21*X21+Y21*Y21)
         DELT11=DELTA1/6.
         DO 7 L=1,NDSM
            DELT12=DELT11*ARETE(L,1)
            BE(L,1)=BE(L,1)+DELT12
            BE(L,2)=BE(L,2)+DELT12
            BE(L,4)=BE(L,4)+DELT12*4.
    7    CONTINUE
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELF(3)) .GE. 20 ) THEN
            XG     = ( X(3) + X(2) ) / 2.
            YG     = ( Y(3) + Y(2) ) / 2.
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(2),XG,YG,N,LONG,ARETE(1,2))
         END IF
         DELTA2=SQRT((X(3)-X(2))**2+(Y(3)-Y(2))**2)
         DELT11=DELTA2/6.
         DO 8 L=1,NDSM
            DELT12=DELT11*ARETE(L,2)
            BE(L,2)=BE(L,2)+DELT12
            BE(L,3)=BE(L,3)+DELT12
            BE(L,5)=BE(L,5)+DELT12*4.
    8    CONTINUE
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELF(4)) .GE. 20 ) THEN
            XG     = ( X(3) + X(1) ) / 2.
            YG     = ( Y(3) + Y(1) ) / 2.
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('FLUX',NOREF(3),XG,YG,N,LONG,ARETE(1,3))
         END IF
         DELTA3=SQRT(X31*X31 + Y31*Y31)
         DELT11=DELTA3/6.
         DO 11 L=1,NDSM
            DELT12=DELT11*ARETE(L,3)
            BE(L,1) = BE(L,1) + DELT12
            BE(L,3) = BE(L,3) + DELT12
            BE(L,6) = BE(L,6) + DELT12*4.
   11    CONTINUE
      END IF
      END
