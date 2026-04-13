      SUBROUTINE ES2P2C(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,X,Y,
     +                   SUR,LSUR,ARET,LARET,NOREF,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( ELASTICITE)
C    ---    INTERPOLATION LAGRANGE P2 SUR UN TRIANGLE ISOPARAMETRIQUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : D LEROY .  PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(NDSM,2,*),BE(NDSM,*),ARET(NDSM,2,*),DELTA,
     +                 DESUR,X21,Y21,X31,Y31,X32,Y32,X41,Y41,
     +                 X42,Y42,X54,Y54,X61,Y61,X63,Y63,X65,Y65
      DIMENSION NOREF(*),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,X31,Y21,Y31,X32,Y32,X41,Y41,
     +              X42,Y42,X54,Y54,X61,Y61,X63,Y63,X65,Y65,NXX(24),
     +              DELTA(6),DESUR(3),NWW(942)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST  = 12*NBREMO*NDSM
      NSTOC   = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 2
      LSUR   = 12*NBREMO*NDSM
      LARET  = 6*NBREMO*NDSM
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 X21 = DBLE(X(2)) - DBLE(X(1))
      Y21 = DBLE(Y(2)) - DBLE(Y(1))
      X31 = DBLE(X(3)) - DBLE(X(1))
      Y31 = DBLE(Y(3)) - DBLE(Y(1))
      X32 = DBLE(X(3)) - DBLE(X(2))
      Y32 = DBLE(Y(3)) - DBLE(Y(2))
      X41 = DBLE(X(4)) - DBLE(X(1))
      Y41 = DBLE(Y(4)) - DBLE(Y(1))
      X42 = DBLE(X(4)) - DBLE(X(2))
      Y42 = DBLE(Y(4)) - DBLE(Y(2))
      X54 = DBLE(X(5)) - DBLE(X(4))
      Y54 = DBLE(Y(5)) - DBLE(Y(4))
      X61 = DBLE(X(6)) - DBLE(X(1))
      Y61 = DBLE(Y(6)) - DBLE(Y(1))
      X63 = DBLE(X(6)) - DBLE(X(3))
      Y63 = DBLE(Y(6)) - DBLE(Y(3))
      X65 = DBLE(X(6)) - DBLE(X(5))
      Y65 = DBLE(Y(6)) - DBLE(Y(5))
      INDICS = 1
    4 CONTINUE
C
C --  INTEGRATION : TERMES SURFACIQUES  ----
C
C --  CALCUL DE DELTA AUX NOEUDS  --
C
      DELTA(1) = ( 3.D0 * X41 + X42 ) * ( 3.D0 * Y61 + Y63 )
     +         - ( 3.D0 * X61 + X63 ) * ( 3.D0 * Y41 + Y42 )
      DELTA(2) = ( 3.D0 * X42 + X41 ) * (-4.D0 * Y54 + Y31 )
     +         + ( 4.D0 * X54 - X31 ) * ( 3.D0 * Y42 + Y41 )
      DELTA(3) = ( 4.D0 * X65 + X21 ) * ( 3.D0 * Y63 + Y61 )
     +         - ( 3.D0 * X63 + X61 ) * ( 4.D0 * Y65 + Y21 )
      DELTA(4) =  X21 * ( 2.D0 * Y54 + Y61 + Y63 )
     +         -  Y21 * ( 2.D0 * X54 + X61 + X63 )
      DELTA(5) = - (2.D0 * X65 + X41 + X42) * (2.D0 * Y54 - Y61 - Y63)
     +         +   (2.D0 * Y65 + Y41 + Y42) * (2.D0 * X54 - X61 - X63)
      DELTA(6) =  Y31 * (-2.D0 * X65 + X41 + X42 )
     +         +  X31 * ( 2.D0 * Y65 - Y41 - Y42 )
      DO 5 J=1,6
         DELTA(J) = DELTA(J) / 6.D0
    5 CONTINUE
C
      NCOMP = 2
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         DO 6 J=1,6
            Z     = 0
            XX = X(J)
            YY = Y(J)
            CALL SPEFOO(NDSDE,XX,YY,Z,NDSM,NCOMP,SUR(1,1,J))
    6    CONTINUE
      END IF
C
      DO 8 N=1,NDSM
         DO 7 J=1,2
            BE(N,J)    = DELTA(1)*SUR(N,J,1) / 10.D0
     +      - ( DELTA(2)*SUR(N,J,2) + DELTA(3)*SUR(N,J,3) ) / 60.D0
     +      - DELTA(5)*SUR(N,J,5) / 15.D0
            BE(N,J+2)  = DELTA(2)*SUR(N,J,2) / 10.D0
     +      - ( DELTA(1)*SUR(N,J,1) + DELTA(3)*SUR(N,J,3) ) / 60.D0
     +      - DELTA(6)*SUR(N,J,6) / 15.D0
            BE(N,J+4)  = DELTA(3)*SUR(N,J,3) / 10.D0
     +      - ( DELTA(1)*SUR(N,J,1) + DELTA(2)*SUR(N,J,2) ) / 60.D0
     +      - DELTA(4)*SUR(N,J,4) / 15.D0
            BE(N,J+6)  = 8.D0*DELTA(4)*SUR(N,J,4) / 15.D0
     +      + 4.D0*( DELTA(5)*SUR(N,J,5) + DELTA(6)*SUR(N,J,6) )/ 15.D0
     +      - DELTA(3)*SUR(N,J,3) / 15.D0
            BE(N,J+8)  = 8.D0*DELTA(5)*SUR(N,J,5) / 15.D0
     +      + 4.D0*( DELTA(6)*SUR(N,J,6) + DELTA(4)*SUR(N,J,4) ) /15.D0
     +      - DELTA(1)*SUR(N,J,1) / 15.D0
            BE(N,J+10) = 8.D0*DELTA(6)*SUR(N,J,6) / 15.D0
     +      + 4.D0*( DELTA(4)*SUR(N,J,4) + DELTA(5)*SUR(N,J,5) ) /15.D0
     +      - DELTA(2)*SUR(N,J,2) / 15.D0
    7    CONTINUE
    8 CONTINUE
C
C   --  INTEGRATION : TERMES DE BORD  ----
C
      IF ( NOREF(1) .NE. 0 ) THEN
         DESUR(1) = DSQRT( (3.D0*X41 + X42)*(3.D0*X41 + X42)
     +                + (3.D0*Y41 + Y42)*(3.D0*Y41 + Y42) ) / 6.D0
         DESUR(2) = DSQRT( (3.D0*X42 + X41)*(3.D0*X42 + X41)
     +                + (3.D0*Y42 + Y41)*(3.D0*Y42 + Y41) ) / 6.D0
         DESUR(3) = 4.D0* DSQRT( X21*X21 + Y21*Y21) / 6.D0
         IF ( ABS(NOTEL(2)) .GE. 20 ) THEN
            DO 9 J=1,3
               K = J
               IF ( J .EQ. 3 ) K = 4
               XX = X(K)
               YY = Y(K)
               CALL SPEFOF(NOREF(1),XX,YY,Z,NDSM,NCOMP,ARET(1,1,J))
    9       CONTINUE
         END IF
         DO 10 N=1,NDSM
            BE(N,1) = BE(N,1) + DESUR(1)*ARET(N,1,1)
            BE(N,2) = BE(N,2) + DESUR(1)*ARET(N,2,1)
            BE(N,3) = BE(N,3) + DESUR(2)*ARET(N,1,2)
            BE(N,4) = BE(N,4) + DESUR(2)*ARET(N,2,2)
            BE(N,7) = BE(N,7) + DESUR(3)*ARET(N,1,3)
            BE(N,8) = BE(N,8) + DESUR(3)*ARET(N,2,3)
   10    CONTINUE
      END IF
C
      IF( NOREF(2) .NE. 0 ) THEN
         X52 = DBLE(X(5)) - DBLE(X(2))
         Y52 = DBLE(Y(5)) - DBLE(Y(2))
         X53 = DBLE(X(5)) - DBLE(X(3))
         Y53 = DBLE(Y(5)) - DBLE(Y(3))
         DESUR(1) = DSQRT( (3.D0*X52 + X53)*(3.D0*X52 + X53)
     +                + (3.D0*Y52 + Y53)*(3.D0*Y52 + Y53) ) / 6.D0
         DESUR(2) = DSQRT( (3.D0*X53 + X52)*(3.D0*X53 + X52)
     +                + (3.D0*Y53 + Y52)*(3.D0*Y53 + Y52) ) / 6.D0
         DESUR(3) = 4.D0* DSQRT( X32*X32 + Y32*Y32) / 6.D0
         IF ( ABS(NOTEL(3)) .GE. 20 ) THEN
            DO 12 J=1,3
               K = J+1
               IF ( J .EQ. 3 ) K = 5
               XX = X(K)
               YY = Y(K)
               CALL SPEFOF(NOREF(2),XX,YY,Z,NDSM,NCOMP,ARET(1,1,J+3))
   12       CONTINUE
         END IF
         DO 13 N=1,NDSM
            BE(N,3) = BE(N,3) + DESUR(1)*ARET(N,1,4)
            BE(N,4) = BE(N,4) + DESUR(1)*ARET(N,2,4)
            BE(N,5) = BE(N,5) + DESUR(2)*ARET(N,1,5)
            BE(N,6) = BE(N,6) + DESUR(2)*ARET(N,2,5)
            BE(N,9) = BE(N,9) + DESUR(3)*ARET(N,1,6)
            BE(N,10)= BE(N,10)+ DESUR(3)*ARET(N,2,6)
   13    CONTINUE
      END IF
C
      IF( NOREF(3) .NE. 0 ) THEN
         DESUR(1) = DSQRT( (3.D0*X63 + X61)*(3.D0*X63 + X61)
     +                + (3.D0*Y63 + Y61)*(3.D0*Y63 + Y61) ) / 6.D0
         DESUR(2) = DSQRT( (3.D0*X61 + X63)*(3.D0*X61 + X63)
     +                + (3.D0*Y61 + Y63)*(3.D0*Y61 + Y63) ) / 6.D0
         DESUR(3) = 4.D0* DSQRT( X31*X31 + Y31*Y31) / 6.D0
         IF ( ABS(NOTEL(4)) .GE. 20 ) THEN
            DO 15 J=1,3
               K = J+2
               IF ( J .EQ. 3 ) K = 6
               IF ( J .EQ. 2 ) K = 1
               XX = X(K)
               YY = Y(K)
               CALL SPEFOF(NOREF(3),XX,YY,Z,NDSM,NCOMP,ARET(1,1,J+6))
   15       CONTINUE
         END IF
         DO 16 N=1,NDSM
            BE(N,5) = BE(N,5) + DESUR(1)*ARET(N,1,7)
            BE(N,6) = BE(N,6) + DESUR(1)*ARET(N,2,7)
            BE(N,1) = BE(N,1) + DESUR(2)*ARET(N,1,8)
            BE(N,2) = BE(N,2) + DESUR(2)*ARET(N,2,8)
            BE(N,11)= BE(N,11)+ DESUR(3)*ARET(N,1,9)
            BE(N,12)= BE(N,12)+ DESUR(3)*ARET(N,2,9)
   16    CONTINUE
      END IF
      END
