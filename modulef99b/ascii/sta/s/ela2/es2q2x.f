       SUBROUTINE ES2Q2X(NBPOL,NPI,POIDS,POL,DP,NOTEL,NDSDE,X,Y,SUR,
     +                   ARET,NOREF,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( ELASTICITE)
C  ---    ELEMENT : LAGRANGE Q2' ISOPARAMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :   PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(NDSM,2,*),BE(NDSM,*),ARET(NDSM,2,*),POIDS(*),
     +                 POL(8,*),DP(2,8,*),DELTA,F11,F12,F21,F22,DESUR,
     +                 SX,SY,X51,X52,X21,X62,X63,X32,X84,X81,X41,X74,
     +                 X73,X43,Y51,Y52,Y21,Y62,Y63,Y32,Y84,Y81,Y41,Y74,
     +                 Y73,Y43
      DIMENSION NOREF(*),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,DELTA(9),F11(9),F12(9),F21(9),
     +              F22(9),NXX(24),DESUR(3),NXY(900)
C
C --  INTEGRATION : TERMES SURFACIQUES  ----
C
C    -----   CALCUL DE DELTA AUX NPI NOEUDS  -----
C
      IF ( INDICS ) 1,1,5
    1 CONTINUE
      DO 2 K=1,NPI
         F11(K) = 0.D0
         F12(K) = 0.D0
         F21(K) = 0.D0
         F22(K) = 0.D0
    2 CONTINUE
      DO 4 K=1,NPI
         DO 3 I=1,NBPOL
            F11(K) = F11(K) + DP(1,I,K) * X(I)
            F12(K) = F12(K) + DP(2,I,K) * X(I)
            F21(K) = F21(K) + DP(1,I,K) * Y(I)
            F22(K) = F22(K) + DP(2,I,K) * Y(I)
    3   CONTINUE
        DELTA(K) = F11(K) * F22(K) - F12(K) * F21(K)
    4 CONTINUE
      INDICS = 1
    5 CONTINUE
      DO 6 N=1,NDSM
         DO 6 I=1,16
            BE(N,I) = 0.D+00
    6 CONTINUE
C
      NCOMP = 2
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         DO 7 J=1,9
            Z  = 0
            XX = 0
            YY = 0
            DO 71 K = 1,8
               XX = XX + POL(K,J) * X(K)
               YY = YY + POL(K,J) * Y(K)
   71       CONTINUE
            CALL SPEFOO(NDSDE,XX,YY,Z,NDSM,NCOMP,SUR(1,1,J))
    7    CONTINUE
      END IF
      DO 10 N=1,NDSM
         DO 9 J=1,NBPOL
            SX = 0.D0
            SY = 0.D0
            DO 8 K=1,NPI
               SX = SX + POIDS(K) * DELTA(K) * POL(J,K) * SUR(N,1,K)
               SY = SY + POIDS(K) * DELTA(K) * POL(J,K) * SUR(N,2,K)
    8       CONTINUE
            BE(N,2*J-1) = SX
            BE(N,2*J  ) = SY
    9    CONTINUE
   10 CONTINUE
C
C   --  INTEGRATION : TERMES DE BORD  ----
C
      IF( NOREF(1) .NE. 0 ) THEN
         X51 = DBLE(X(5)) - DBLE(X(1))
         Y51 = DBLE(Y(5)) - DBLE(Y(1))
         X52 = DBLE(X(5)) - DBLE(X(2))
         Y52 = DBLE(Y(5)) - DBLE(Y(2))
         X21 = DBLE(X(2)) - DBLE(X(1))
         Y21 = DBLE(Y(2)) - DBLE(Y(1))
         DESUR(1) = DSQRT( (3.D0*X51 + X52)*(3.D0*X51 + X52)
     +                + (3.D0*Y51 + Y52)*(3.D0*Y51 + Y52) ) / 6.D0
         DESUR(2) = DSQRT( (3.D0*X52 + X51)*(3.D0*X52 + X51)
     +                + (3.D0*Y52 + Y51)*(3.D0*Y52 + Y51) ) / 6.D0
         DESUR(3) = 4.D0* DSQRT( X21*X21 + Y21*Y21) / 6.D0
         IF ( ABS(NOTEL(2)) .GE. 20 ) THEN
            DO 11 J=1,3
               K = J
               IF ( J .EQ. 3 ) K = 5
               XX = X(K)
               YY = Y(K)
               CALL SPEFOF(NOREF(1),XX,YY,Z,NDSM,NCOMP,ARET(1,1,J))
   11       CONTINUE
         END IF
         DO 12 N=1,NDSM
            BE(N,1 ) = BE(N,1 ) + DESUR(1)*ARET(N,1,1)
            BE(N,2 ) = BE(N,2 ) + DESUR(1)*ARET(N,2,1)
            BE(N,3 ) = BE(N,3 ) + DESUR(2)*ARET(N,1,2)
            BE(N,4 ) = BE(N,4 ) + DESUR(2)*ARET(N,2,2)
            BE(N,9 ) = BE(N,9 ) + DESUR(3)*ARET(N,1,3)
            BE(N,10) = BE(N,10) + DESUR(3)*ARET(N,2,3)
   12    CONTINUE
      END IF
C
      IF( NOREF(2) .NE. 0 ) THEN
         X62 = DBLE(X(6)) - DBLE(X(2))
         Y62 = DBLE(Y(6)) - DBLE(Y(2))
         X63 = DBLE(X(6)) - DBLE(X(3))
         Y63 = DBLE(Y(6)) - DBLE(Y(3))
         X32 = DBLE(X(3)) - DBLE(X(2))
         Y32 = DBLE(Y(3)) - DBLE(Y(2))
         DESUR(1) = DSQRT( (3.D0*X62 + X63)*(3.D0*X62 + X63)
     +                + (3.D0*Y62 + Y63)*(3.D0*Y62 + Y63) ) / 6.D0
         DESUR(2) = DSQRT( (3.D0*X63 + X62)*(3.D0*X63 + X62)
     +                + (3.D0*Y63 + Y62)*(3.D0*Y63 + Y62) ) / 6.D0
         DESUR(3) = 4.D0* DSQRT( X32*X32 + Y32*Y32) / 6.D0
         IF ( ABS(NOTEL(3)) .GE. 20 ) THEN
            DO 13 J=1,3
               K = J+1
               IF ( J .EQ. 3 ) K = 6
               XX = X(K)
               YY = Y(K)
               CALL SPEFOF(NOREF(2),XX,YY,Z,NDSM,NCOMP,ARET(1,1,J+3))
   13       CONTINUE
         END IF
         DO 14 N=1,NDSM
            BE(N,3 ) = BE(N,3 ) + DESUR(1)*ARET(N,1,4)
            BE(N,4 ) = BE(N,4 ) + DESUR(1)*ARET(N,2,4)
            BE(N,5 ) = BE(N,5 ) + DESUR(2)*ARET(N,1,5)
            BE(N,6 ) = BE(N,6 ) + DESUR(2)*ARET(N,2,5)
            BE(N,11) = BE(N,11) + DESUR(3)*ARET(N,1,6)
            BE(N,12) = BE(N,12) + DESUR(3)*ARET(N,2,6)
   14    CONTINUE
      END IF
C
      IF( NOREF(3) .NE. 0 ) THEN
         X73 = DBLE(X(7)) - DBLE(X(3))
         Y73 = DBLE(Y(7)) - DBLE(Y(3))
         X74 = DBLE(X(7)) - DBLE(X(4))
         Y74 = DBLE(Y(7)) - DBLE(Y(4))
         X43 = DBLE(X(4)) - DBLE(X(3))
         Y43 = DBLE(Y(4)) - DBLE(Y(3))
         DESUR(1) = DSQRT( (3.D0*X73 + X74)*(3.D0*X73 + X74)
     +                + (3.D0*Y73 + Y74)*(3.D0*Y73 + Y74) ) / 6.D0
         DESUR(2) = DSQRT( (3.D0*X74 + X73)*(3.D0*X74 + X73)
     +                + (3.D0*Y74 + Y73)*(3.D0*Y74 + Y73) ) / 6.D0
         DESUR(3) = 4.D0* DSQRT( X43*X43 + Y43*Y43) / 6.D0
         IF ( ABS(NOTEL(4)) .GE. 20 ) THEN
            DO 16 J=1,3
               K = J+2
               IF ( J .EQ. 3 ) K = 7
               XX = X(K)
               YY = Y(K)
               CALL SPEFOF(NOREF(3),XX,YY,Z,NDSM,NCOMP,ARET(1,1,J+6))
   16       CONTINUE
         END IF
         DO 17 N=1,NDSM
            BE(N,5 ) = BE(N,5 ) + DESUR(1)*ARET(N,1,7)
            BE(N,6 ) = BE(N,6 ) + DESUR(1)*ARET(N,2,7)
            BE(N,7 ) = BE(N,7 ) + DESUR(2)*ARET(N,1,8)
            BE(N,8 ) = BE(N,8 ) + DESUR(2)*ARET(N,2,8)
            BE(N,13) = BE(N,13) + DESUR(3)*ARET(N,1,9)
            BE(N,14) = BE(N,14) + DESUR(3)*ARET(N,2,9)
   17    CONTINUE
      END IF
C
      IF( NOREF(4) .NE. 0 ) THEN
         X81 = DBLE(X(8)) - DBLE(X(1))
         Y81 = DBLE(Y(8)) - DBLE(Y(1))
         X84 = DBLE(X(8)) - DBLE(X(4))
         Y84 = DBLE(Y(8)) - DBLE(Y(4))
         X41 = DBLE(X(4)) - DBLE(X(1))
         Y41 = DBLE(Y(4)) - DBLE(Y(1))
         DESUR(1) = DSQRT( (3.D0*X84 + X81)*(3.D0*X84 + X81)
     +                + (3.D0*Y84 + Y81)*(3.D0*Y84 + Y81) ) / 6.D0
         DESUR(2) = DSQRT( (3.D0*X81 + X84)*(3.D0*X81 + X84)
     +                + (3.D0*Y81 + Y84)*(3.D0*Y81 + Y84) ) / 6.D0
         DESUR(3) = 4.D0* DSQRT( X41*X41 + Y41*Y41) / 6.D0
         IF ( ABS(NOTEL(5)) .GE. 20 ) THEN
            DO 19 J=1,3
               K = J+3
               IF ( J .EQ. 3 ) K = 8
               IF ( J .EQ. 2 ) K = 1
               XX = X(K)
               YY = Y(K)
               CALL SPEFOF(NOREF(4),XX,YY,Z,NDSM,NCOMP,ARET(1,1,J+9))
   19       CONTINUE
         END IF
         DO 20 N=1,NDSM
            BE(N,7 ) = BE(N,7 ) + DESUR(1)*ARET(N,1,10)
            BE(N,8 ) = BE(N,8 ) + DESUR(1)*ARET(N,2,10)
            BE(N,1 ) = BE(N,1 ) + DESUR(2)*ARET(N,1,11)
            BE(N,2 ) = BE(N,2 ) + DESUR(2)*ARET(N,2,11)
            BE(N,15) = BE(N,15) + DESUR(3)*ARET(N,1,12)
            BE(N,16) = BE(N,16) + DESUR(3)*ARET(N,2,12)
   20    CONTINUE
      END IF
      END
