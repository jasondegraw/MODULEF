      SUBROUTINE ER2P1D(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SUR,LSUR,NDSDE,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR
C    ---   INTERPOLATION LAGRANGE DEGRE 1 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY  PL GEORGE  . INRIA .
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE( *),X21,Y21,X31,Y31,X32,Y32,DELTA,
     +                 DELT,E,ES
      DIMENSION NOTEL(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,X21,X31,Y21,Y31,X32,Y32,DELTA,
     +              ES(6),E(6),NWW(982)
C
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 21*NBREMO
      NSTOC  = 1
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LSUR  = 6*NBREMO
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 X21  = DBLE(X(2)) - DBLE(X(1))
      Y21  = DBLE(Y(2)) - DBLE(Y(1))
      X31  = DBLE(X(3)) - DBLE(X(1))
      Y31  = DBLE(Y(3)) - DBLE(Y(1))
      X32  = DBLE(X(3)) - DBLE(X(2))
      Y32  = DBLE(Y(3)) - DBLE(Y(2))
      DELTA = X21*Y31 - X31*Y21
      INDICS = 1
C
    4 IF(INDICE) 5,5,10
    5 CONTINUE
      LOPT = NOTEL(1)
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XX =  ( X(1) + X(2) + X(3) ) / 3.
         YY =  ( Y(1) + Y(2) + Y(3) ) / 3.
         Z  = 0.
         NCOMP = 1
         LONG  = 2
         IF ( NOTEL(1) .LE. 0 ) LONG = 6
         CALL SPELAS(NDSDE,XX,YY,Z,LONG,NCOMP,SUR)
         LOPT = NOTEL(1) - 20
      END IF
      CALL E72ELA(LOPT,SUR,E)
      INDICE = 1
      CALL TRTATA(E,ES,6*NBREMO)
   10 CONTINUE
      DELT = 0.5D+00 / DELTA
      DO 11 J=1,6
         E(J) = ES(J) * DELT
   11 CONTINUE
C
C  -----      COEFFICIENT DE LA MATRICE ELEMENTAIRE     -----
C
      AE(1)  =   E(1)*Y32*Y32 - 2D0*E(4)*X32*Y32          + E(6)*X32*X32
      AE(4)  = - E(1)*Y31*Y32 + E(4)*(X31*Y32 + X32*Y31)  - E(6)*X31*X32
      AE(6)  =   E(1)*Y31*Y31 - 2D0*E(4)*X31*Y31          + E(6)*X31*X31
      AE(11) =   E(1)*Y21*Y32 - E(4)*(X21*Y32 + X32*Y21)  + E(6)*X21*X32
      AE(13) = - E(1)*Y21*Y31 + E(4)*(X21*Y31 + X31*Y21)  - E(6)*X21*X31
      AE(15) =   E(1)*Y21*Y21 - 2D0*E(4)*X21*Y21          + E(6)*X21*X21
      AE(2)  = - (E(2) + E(6))*X32*Y32 + E(4)*Y32*Y32     + E(5)*X32*X32
      AE(5)  =   E(2)*X32*Y31 - E(4)*Y32*Y31-E(5)*X32*X31 + E(6)*X31*Y32
      AE(12) = - E(2)*X32*Y21 + E(4)*Y32*Y21+E(5)*X32*X21 - E(6)*X21*Y32
      AE(3)  =   E(3)*X32*X32 - 2D0*E(5)*X32*Y32          + E(6)*Y32*Y32
      AE(7)  =   E(2)*X31*Y32 - E(4)*Y31*Y32-E(5)*X31*X32 + E(6)*X32*Y31
      AE(9)  = - (E(2) + E(6))*X31*Y31 + E(4)*Y31*Y31     + E(5)*X31*X31
      AE(14) =   E(2)*X31*Y21 - E(4)*Y31*Y21-E(5)*X31*X21 + E(6)*X21*Y31
      AE(8)  = - E(3)*X31*X32 + E(5)*(X32*Y31 + X31*Y32)  - E(6)*Y31*Y32
      AE(10) =   E(3)*X31*X31 - 2D0*E(5)*X31*Y31          + E(6)*Y31*Y31
      AE(16) = - E(2)*X21*Y32 + E(4)*Y21*Y32+E(5)*X21*X32 - E(6)*X32*Y21
      AE(18) =   E(2)*X21*Y31 - E(4)*Y21*Y31-E(5)*X21*X31 + E(6)*X31*Y21
      AE(20) = - (E(2) + E(6))*X21*Y21 + E(4)*Y21*Y21     + E(5)*X21*X21
      AE(17) =   E(3)*X21*X32 - E(5)*(X32*Y21 + X21*Y32)  + E(6)*Y21*Y32
      AE(19) = - E(3)*X21*X31 + E(5)*(X31*Y21 + X21*Y31)  - E(6)*Y21*Y31
      AE(21) =   E(3)*X21*X21 - 2D0*E(5)*X21*Y21          + E(6)*Y21*Y21
C
      END
