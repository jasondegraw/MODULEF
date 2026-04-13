      SUBROUTINE TR2Q1D(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                  X,Y,SUR,LSUR,ARET,LARET,NOREF,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE THERMIQUE DE RAIDEUR
C   ---    INTERPOLATION DE LAGRANGE Q1 SUR UN QUADRANGLE DROIT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES : VOIR LA BROCHURE 95 OU S.P. TR2P1D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY INRIA
C  ....................................................................
      DIMENSION X(*),Y(*),SUR(*),ARET(*),NOREF(*),AE(*),NOTELM(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,Y21,X31,Y31,X32,Y32,X41,Y41,
     +              X42,Y42,X43,Y43,DELT1,DELT2,DELT3,DELT4,NWW(1004)
C
      NSTOC  = 1
      NMMAST = 10
      IF ( NOCAL .LE. 1 ) THEN
         NTYTA = 2
         NINDI = 1
         LSUR  = 3
         LARET = 1
         RETURN
      END IF
      IF ( INDICS .LE. 0 ) THEN
         X21  = X(2) - X(1)
         X31  = X(3) - X(1)
         X41  = X(4) - X(1)
         X32  = X(3) - X(2)
         X42  = X(4) - X(2)
         X43  = X(4) - X(3)
         Y21  = Y(2) - Y(1)
         Y31  = Y(3) - Y(1)
         Y41  = Y(4) - Y(1)
         Y32  = Y(3) - Y(2)
         Y42  = Y(4) - Y(2)
         Y43  = Y(4) - Y(3)
         DELT1  = X21*Y41 - X41*Y21
         DELT2  = X21*Y32 - X32*Y21
         DELT3  = X32*Y43 - X43*Y32
         DELT4  = X41*Y43 - X43*Y41
         INDICS  = 1
      END IF
      IF ( ABS(NOTELM(1)) .GE. 20 ) THEN
         XG     = ( X(1) + X(2) + X(3) + X(4) ) / 4.
         YG     = ( Y(1) + Y(2) + Y(3) + Y(4) ) / 4.
         LONG   = 1
         IF ( NOTELM(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SUR(1))
      END IF
C
      IF ( NOTELM(1) .LT. 0 ) THEN
C        --  CAS ANISOTROPE
         CK1  = SUR(1)
         CK2  = SUR(2)
         CK3  = SUR(3)
      ELSE
C        -- CAS ISOTROPE
         CK1  = SUR(1)
         CK2  = 0.0
         CK3  = SUR(1)
      END IF
C
C     -----  CALCUL DE AE  -----
C
      AE(1) = (CK1*Y42*Y42 + CK3*X42*X42 - 2.*CK2*X42*Y42) / DELT1
     +      + (CK1*Y32*Y32 + CK3*X32*X32 - 2.*CK2*X32*Y32) / DELT2
     +      + (CK1*Y43*Y43 + CK3*X43*X43 - 2.*CK2*X43*Y43) / DELT4
      AE(2) =-(CK1*Y41*Y42 + CK3*X41*X42 -CK2*(X41*Y42+X42*Y41)) / DELT1
     +      - (CK1*Y31*Y32 + CK3*X31*X32 -CK2*(X31*Y32+X32*Y31)) / DELT2
      AE(3) = (CK1*Y41*Y41 + CK3*X41*X41 - 2.*CK2*X41*Y41) / DELT1
     +      + (CK1*Y31*Y31 + CK3*X31*X31 - 2.*CK2*X31*Y31) / DELT2
     +      + (CK1*Y43*Y43 + CK3*X43*X43 - 2.*CK2*X43*Y43) / DELT3
      AE(4) =-(CK1*Y41*Y43 + CK3*X41*X43 -CK2*(X41*Y43+X43*Y41)) / DELT4
     +      + (CK1*Y21*Y32 + CK3*X21*X32 -CK2*(X21*Y32+X32*Y21)) / DELT2
      AE(5) =-(CK1*Y42*Y43 + CK3*X42*X43 -CK2*(X42*Y43+X43*Y42)) / DELT3
     +      - (CK1*Y21*Y31 + CK3*X21*X31 -CK2*(X21*Y31+X31*Y21)) / DELT2
      AE(6) = (CK1*Y41*Y41 + CK3*X41*X41 - 2.*CK2*X41*Y41) / DELT4
     +      + (CK1*Y21*Y21 + CK3*X21*X21 - 2.*CK2*X21*Y21) / DELT2
     +      + (CK1*Y42*Y42 + CK3*X42*X42 - 2.*CK2*X42*Y42) / DELT3
      AE(7) =+(CK1*Y21*Y42 + CK3*X21*X42 -CK2*(X21*Y42+X42*Y21)) / DELT1
     +      + (CK1*Y31*Y43 + CK3*X31*X43 -CK2*(X31*Y43+X43*Y31)) / DELT4
      AE(8) =-(CK1*Y21*Y41 + CK3*X21*X41 -CK2*(X21*Y41+X41*Y21)) / DELT1
     +      + (CK1*Y43*Y32 + CK3*X43*X32 -CK2*(X32*Y43+X43*Y32)) / DELT3
      AE(9) =-(CK1*Y41*Y31 + CK3*X41*X31 -CK2*(X31*Y41+X41*Y31)) / DELT4
     +      - (CK1*Y42*Y32 + CK3*X42*X32 -CK2*(X32*Y42+X42*Y32)) / DELT3
      AE(10)= (CK1*Y21*Y21 + CK3*X21*X21 - 2.*CK2*X21*Y21) / DELT1
     +      + (CK1*Y32*Y32 + CK3*X32*X32 - 2.*CK2*X32*Y32) / DELT3
     +      + (CK1*Y31*Y31 + CK3*X31*X31 - 2.*CK2*X31*Y31) / DELT4
C
      DO 8 J=1,10
         AE(J) = AE(J) / 4.
    8 CONTINUE
C
C  ----- CALCUL DE  LA CONTRIBUTION DUE AU BORD  -----
C
      IF ( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTELM(2)) .GE. 20 ) THEN
            XG     = ( X(1) + X(2) ) / 2.
            YG     = ( Y(1) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(1),XG,YG,N,LONG,ARET(1))
         END IF
         DELTA = ARET(1) * SQRT(X21*X21 + Y21*Y21) / 6.
         AE(1) = AE(1) + DELTA * 2.
         AE(2) = AE(2) + DELTA
         AE(3) = AE(3) + DELTA * 2.
      END IF
C
      IF ( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTELM(3)) .GE. 20 ) THEN
            XG     = ( X(3) + X(2) ) / 2.
            YG     = ( Y(3) + Y(2) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(2),XG,YG,N,LONG,ARET(2))
         END IF
         DELTA = ARET(2) * SQRT(X32*X32 + Y32*Y32) / 6.
         AE(3) = AE(3) + DELTA * 2.
         AE(5) = AE(5) + DELTA
         AE(6) = AE(6) + DELTA * 2.
      END IF
C
      IF ( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTELM(4)) .GE. 20 ) THEN
            XG     = ( X(3) + X(4) ) / 2.
            YG     = ( Y(3) + Y(4) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(3),XG,YG,N,LONG,ARET(3))
         END IF
         DELTA = ARET(3) * SQRT(X43*X43 + Y43*Y43) / 6.
         AE(6) = AE(6) + DELTA * 2.
         AE(9) = AE(9) + DELTA
         AE(10) = AE(10) + DELTA * 2.
      END IF
C
      IF ( NOREF(4) .GT. 0 ) THEN
         IF ( ABS(NOTELM(5)) .GE. 20 ) THEN
            XG     = ( X(1) + X(4) ) / 2.
            YG     = ( Y(1) + Y(4) ) / 2.
            LONG   = 1
            N      = 0
            CALL SPUTTH('ECHA',NOREF(4),XG,YG,N,LONG,ARET(4))
         END IF
         DELTA = ARET(4) * SQRT(X41*X41 + Y41*Y41) / 6.
         AE(1) = AE(1) + DELTA * 2.
         AE(7) = AE(7) + DELTA
         AE(10) = AE(10) + DELTA * 2.
      END IF
      END
