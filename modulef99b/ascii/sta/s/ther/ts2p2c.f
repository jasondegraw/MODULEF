       SUBROUTINE TS2P2C(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,
     +                   X,Y,SUR,LSUR,ARET,LARET,NOREF,NDSM,BE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : CALCUL DES NDSM SECONDS MEMBRES ELEMENTAIRES ( THERMIQUE )
C    ---    INTERPOLATION LAGRANGE P2 SUR UN TRIANGLE ISOPARAMETRIQUE
C    PARAMETRE D'ENTREE : VOIR TS2P1D
C    ------------------
C    PARAMETRE RESULTAT :
C    -------------------
C    BE     : BE(NDSM,6) LES NDSM SECONDS MEMBRES ELEMENTAIRES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : D LEROY M VIDRASCU .  PL GEORGE  .INRIA.
C  ....................................................................
      REAL X(*),Y(*)
      DIMENSION SUR(NDSM,*),BE(NDSM,*),ARET(NDSM,*)
      INTEGER NOREF(*),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,X21,X31,X41,X42,X54,X61,X63,X65,
     +              Y21,Y31,Y41,Y42,Y54,Y61,Y63,Y65,DELTA(6),DESUR(3),
     +              POIDA(3),NWW(992)
C
      NMMAST  = 6*NDSM
      NSTOC   = -1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 2
         NTYTA  = 2
         LSUR   = 6*NDSM
         LARET  = 3*NDSM
         RETURN
      END IF
C
      IF ( INDICS .LE. 0 ) THEN
         X21 = (X(2)) - (X(1))
         Y21 = (Y(2)) - (Y(1))
         X31 = (X(3)) - (X(1))
         Y31 = (Y(3)) - (Y(1))
         X41 = (X(4)) - (X(1))
         Y41 = (Y(4)) - (Y(1))
         X42 = (X(4)) - (X(2))
         Y42 = (Y(4)) - (Y(2))
         X54 = (X(5)) - (X(4))
         Y54 = (Y(5)) - (Y(4))
         X61 = (X(6)) - (X(1))
         Y61 = (Y(6)) - (Y(1))
         X63 = (X(6)) - (X(3))
         Y63 = (Y(6)) - (Y(3))
         X65 = (X(6)) - (X(5))
         Y65 = (Y(6)) - (Y(5))
         INDICS = 1
      END IF
C
C     --  INTEGRATION : TERMES SURFACIQUES  ----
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
      DO 6 N=1,NDSM
         DO 6 I=1,6
            BE(N,I) = 0.D+00
    6 CONTINUE
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         DO 1 L=1,6
            XG = X(L)
            YG = Y(L)
            LONG   = NDSM
            N      = 0
            CALL SPUTTH('SOUR',NDSDE,XG,YG,N,LONG,SUR(1,L))
    1    CONTINUE
      END IF
C
      DO 8 N=1,NDSM
         BE(N,1)    = DELTA(1)*SUR(N,1) / 10.D0
     +          - ( DELTA(2)*SUR(N,2) + DELTA(3)*SUR(N,3) ) / 60.D0
     +          - DELTA(5)*SUR(N,5) / 15.D0
         BE(N,2)  = DELTA(2)*SUR(N,2) / 10.D0
     +          - ( DELTA(1)*SUR(N,1) + DELTA(3)*SUR(N,3) ) / 60.D0
     +          - DELTA(6)*SUR(N,6) / 15.D0
         BE(N,3)  = DELTA(3)*SUR(N,3) / 10.D0
     +          - ( DELTA(1)*SUR(N,1) + DELTA(2)*SUR(N,2) ) / 60.D0
     +          - DELTA(4)*SUR(N,4) / 15.D0
         BE(N,4)  = 8.D0*DELTA(4)*SUR(N,4) / 15.D0
     +      + 4.D0*( DELTA(5)*SUR(N,5) + DELTA(6)*SUR(N,6) )/ 15.D0
     +          - DELTA(3)*SUR(N,3) / 15.D0
         BE(N,5)  = 8.D0*DELTA(5)*SUR(N,5) / 15.D0
     +      + 4.D0*( DELTA(6)*SUR(N,6) + DELTA(4)*SUR(N,4) ) /15.D0
     +      - DELTA(1)*SUR(N,1) / 15.D0
         BE(N,6) = 8.D0*DELTA(6)*SUR(N,6) / 15.D0
     +       + 4.D0*( DELTA(4)*SUR(N,4) + DELTA(5)*SUR(N,5) ) /15.D0
     +       - DELTA(2)*SUR(N,2) / 15.D0
    8 CONTINUE
C
C     --  INTEGRATION : TERMES DE BORD  ----
C
      POIDA(1) = 1./6.
      POIDA(2) = POIDA(1)
      POIDA(3) = 4. * POIDA(1)
      IF( NOREF(1) .GT. 0 ) THEN
         IF ( ABS(NOTEL(2)) .GE. 20 ) THEN
            DO 9 L=1,3
               LL = L
               IF ( L .EQ. 3 ) LL = 4
               XG     = X(LL)
               YG     = Y(LL)
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(1),XG,YG,N,LONG,ARET(1,L))
    9       CONTINUE
         END IF
         I1  = 1
         I2  = 2
         I12 = 4
         CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
         DO 10 N=1,NDSM
            BE(N,1) = BE(N,1) + DESUR(1)*ARET(N,1)
            BE(N,2) = BE(N,2) + DESUR(2)*ARET(N,2)
            BE(N,4) = BE(N,4) + DESUR(3)*ARET(N,3)
   10    CONTINUE
      END IF
C
      IF( NOREF(2) .GT. 0 ) THEN
         IF ( ABS(NOTEL(3)) .GE. 20 ) THEN
            DO 11 L=1,3
               LL = L + 1
               IF ( L .EQ. 3 ) LL = 5
               XG     = X(LL)
               YG     = Y(LL)
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(2),XG,YG,N,LONG,ARET(1,L+3))
   11       CONTINUE
         END IF
         I1  = 2
         I2  = 3
         I12 = 5
         CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
         DO 13 N=1,NDSM
            BE(N,2) = BE(N,2) + DESUR(1)*ARET(N,4)
            BE(N,3) = BE(N,3) + DESUR(2)*ARET(N,5)
            BE(N,5) = BE(N,5) + DESUR(3)*ARET(N,6)
   13    CONTINUE
      END IF
C
      IF( NOREF(3) .GT. 0 ) THEN
         IF ( ABS(NOTEL(4)) .GE. 20 ) THEN
            DO 14 L=1,3
               LL = L + 2
               IF ( L .EQ. 2 ) LL = 1
               IF ( L .EQ. 3 ) LL = 6
               XG     = X(LL)
               YG     = Y(LL)
               LONG   = NDSM
               N      = 0
               CALL SPUTTH('FLUX',NOREF(3),XG,YG,N,LONG,ARET(1,L+6))
   14       CONTINUE
         END IF
         I1  = 3
         I2  = 1
         I12 = 6
         CALL T12SUR(X,Y,I1,I2,I12,POIDA,DESUR)
         DO 16 N=1,NDSM
            BE(N,3) = BE(N,3) + DESUR(1)*ARET(N,7)
            BE(N,1) = BE(N,1) + DESUR(2)*ARET(N,8)
            BE(N,6) = BE(N,6) + DESUR(3)*ARET(N,9)
   16    CONTINUE
      END IF
      END
