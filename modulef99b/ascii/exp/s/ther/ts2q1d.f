      SUBROUTINE TS2Q1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,SUR,LSUR,ARET,LARET,NOREF,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCUL DU SECOND MEMBRE  ELEMENTAIRE THERMIQUE
C   ---   INTERPOLATION LAGRANGE DEGRE 1 SUR LE QUADRANGLE DROIT
C   PARAMETRES D'ENTREE :  VOIR TS2P1D
C   -------------------
C   PARAMETRE RESULTAT :
C   -------------------
C   BE     : SECOND MEMBRE ELEMENTAIRE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DANIELE LEROY IRIA OCTOBRE 1978
C  ....................................................................
      DIMENSION X(*),Y(*),SUR(NDSM,*),ARET(NDSM,*),BE(NDSM,*)
      INTEGER NOREF(*),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,X41,Y41,
     +              X42,Y42,X43,Y43,DELT1,DELT2,DELT3,DELT4,NWW(1004)
C
      NMMAST  = 4*NDSM
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI   = 2
         NTYTA   = 2
         LARET   = 2*NDSM
         LSUR    = 4*NDSM
         RETURN
      END IF
C
      IF ( INDICS .LE. 1 ) THEN
         X21 = X(2) - X(1)
         X31 = X(3) - X(1)
         X41 = X(4) - X(1)
         X32 = X(3) - X(2)
         X42 = X(4) - X(2)
         X43 = X(4) - X(3)
         Y21 = Y(2) - Y(1)
         Y31 = Y(3) - Y(1)
         Y41 = Y(4) - Y(1)
         Y32 = Y(3) - Y(2)
         Y42 = Y(4) - Y(2)
         Y43 = Y(4) - Y(3)
         DELT1 = X21*Y41 - X41*Y21
         DELT2 = X21*Y32 - X32*Y21
         DELT3 = X32*Y43 - X43*Y32
         DELT4 = X41*Y43 - X43*Y41
         INDICS = 1
      END IF
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         DO 1 L=1,4
            XG = X(L)
            YG = Y(L)
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('SOUR',NDSDE,XG,YG,N,LONG,SUR(1,L))
    1    CONTINUE
      END IF
      DO 5 N =1,NDSM
         BE(N,1) = SUR(N,1) * DELT1
         BE(N,2) = SUR(N,2) * DELT2
         BE(N,3) = SUR(N,3) * DELT3
         BE(N,4) = SUR(N,4) * DELT4
    5 CONTINUE
C
C    CONTRIBUTION DES INTEGRALES DE SURFACE
C
      IF( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTEL(2)) .GE. 20 ) THEN
            DO 81 L=1,2
               XG     = X(L)
               YG     = Y(L)
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(1),XG,YG,N,LONG,ARET(1,L))
   81       CONTINUE
         END IF
         DELT1 = 2. * SQRT(X21*X21 + Y21*Y21)
         DO 7 N=1,NDSM
            BE(N,1) = BE(N,1) + DELT1 *  ARET(N,1)
            BE(N,2) = BE(N,2) + DELT1 *  ARET(N,2)
    7    CONTINUE
      END IF
C
      IF( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTEL(3)) .GE. 20 ) THEN
            DO 101 L=1,2
               XG     = X(L+1)
               YG     = Y(L+1)
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(2),XG,YG,N,LONG,ARET(1,L+2))
  101       CONTINUE
         END IF
         DELT1 = 2. * SQRT(X32*X32 + Y32*Y32)
         DO 10 N=1,NDSM
            BE(N,2) = BE(N,2) + DELT1 * ARET(N,3)
            BE(N,3) = BE(N,3) + DELT1 * ARET(N,4)
   10    CONTINUE
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTEL(4)) .GE. 20 ) THEN
            DO 131 L=1,2
               XG     = X(L+2)
               YG     = Y(L+2)
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(3),XG,YG,N,LONG,ARET(1,L+4))
  131       CONTINUE
         END IF
         DELT1 = 2. * SQRT(X43*X43 + Y43*Y43)
         DO 13 N =1,NDSM
            BE(N,3) = BE(N,3) + DELT1 * ARET(N,5)
            BE(N,4) = BE(N,4) + DELT1 * ARET(N,6)
   13    CONTINUE
      END IF
C
      IF( NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTEL(5)) .GE. 20 ) THEN
            DO 161 L=1,2
               L1 = L + 3
               IF ( L1 .GT. 4 ) L1 = 1
               XG     = X(L1)
               YG     = Y(L1)
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(4),XG,YG,N,LONG,ARET(1,L+6))
  161       CONTINUE
         END IF
         DELT1 = 2. * SQRT(X41*X41 + Y41*Y41)
         DO 16 N=1,NDSM
            BE(N,4) = BE(N,4) + DELT1 * ARET(N,7)
            BE(N,1) = BE(N,1) + DELT1 * ARET(N,8)
   16    CONTINUE
      END IF
C
      DO 18 I=1,4
         DO 18 N=1,NDSM
   18       BE(N,I) = BE(N,I) / 4.
      END
