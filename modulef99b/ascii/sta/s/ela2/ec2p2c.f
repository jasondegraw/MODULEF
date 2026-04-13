      SUBROUTINE EC2P2C(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,X,Y,
     +                  SUR,LSUR, NSIGMA,SIGMAE,DSIGMA)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C   ---    AU BARYCENTRE DE CHAQUE TRIANGLE ( NOTEL = 1, 2, -1, -2 )
C          AUX 3 SOMMETS DE CHAQUE TRIANGLE ( NOTEL = 3, 4, -3, -4 )
C     INTERPOLATION LAGRANGE DEGRE 2 SUR UN TRIANGLE ISOPARAMETRIQUE
C   PARAMETRES : VOIR BROCHURE 95
C   ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : D.LEROY PL.GEORGE & S.DINARI . INRIA .
C  ...................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),DSIGMA(  *),X21,Y21,X31,Y31,X32,Y32,
     +                 X41,Y41,X42,Y42,X54,Y54,X61,Y61,X63,Y63,X65,Y65,
     +                 C,E,ES,DELTA,S,ED,EDFP,DP,DFINV,DFIDP
      DIMENSION NSIGMA(10),SIGMAE(*),IJT(12),DP(2,6,4),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,X21,X31,Y21,Y31,X32,Y32,
     +              X41,Y41,X42,Y42,X54,Y54,X61,Y61,X63,Y63,X65,Y65,
     +              ES(6),E(6),ED(6),DFINV(2,2,4),EDFP(3,6),DFIDP(2,6),
     +              NWW(856)
      DATA IJT/ 1, 3, 5, 7, 9, 11, 2, 4, 6, 8, 10, 12/
      DATA DP/ 2*-1.D+00 , 1.D+00, 2*0.D00 , 1.D+00, 0.D00 ,
     +         -4.D+00 , 2*4.D+00 , -4.D+00 , 0.D00,
     +         2*-3.D+00 , -1.D+00 , 2*0.D+00 , -1.D+00 , 4.D+00 ,
     +         4*0.D+00  , 4.D+00 ,
     +         2*1.D+00 , 3.D+00 , 2*0.D+00 , -1.D+00 , 2*-4.D+00 ,
     +         0.D+00   , 4.D+00 , 2*0.D+00 ,
     +         2*1.D+00 , -1.D+00 , 2*0.D+00 , 3.D+00 , 2*0.D+00 ,
     +         4.D+00   ,  0.D+00 , 2*-4.D+00/
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 12 +  36 * NBREMO
      NOTELA = IABS(NOTEL(1))
      NOTELA = MOD(NOTELA,20)
      IF (NOTELA.GE.3) NMMAST = 16 + 108*NBREMO
      NSTOC  = -1
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 1
      LSUR   = 6*NBREMO
      RETURN
C
    2 IF(INDICS) 3,3,4
    3 X21 = DBLE(X(2)) - DBLE(X(1))
      X31 = DBLE(X(3)) - DBLE(X(1))
      Y21 = DBLE(Y(2)) - DBLE(Y(1))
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
C
    4 IF(INDICE) 5,5,10
    5 MOTEL = NOTEL(1)
      IF ( MOTEL .GT. 0 ) THEN
         MOTEL = MOD(MOTEL,20)
         IF ( MOTEL.GT.2 ) MOTEL = MOTEL- 2
      END IF
      LOPT = MOTEL
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XX = - (X(1)+X(2)+X(3)) / 9. + 4.* (X(4)+X(5)+X(6)) / 9.
         YY = - (Y(1)+Y(2)+Y(3)) / 9. + 4.* (Y(4)+Y(5)+Y(6)) / 9.
         Z  = 0.
         NCOMP = 1
         LONG  = 2
         IF ( NOTEL(1) .LE. 0 ) LONG = 6
         CALL SPELAS(NDSDE,XX,YY,Z,LONG,NCOMP,SUR)
      END IF
      CALL E72ELA(LOPT,SUR,E)
      INDICE = 1
      CALL TRTATA(E,ES,6*NBREMO)
   10 CONTINUE
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES
C     -- PREMIERE PARTIE DU TABLEAU
      NSIGMA(1) = 1
      NSIGMA(2) = 10
      NSIGMA(3) = 12
      NSIGMA(4) = 2
      NSIGMA(5) = 2
      NSIGMA(6) = 1
      NSIGMA(7) = NTYTA
      NSIGMA(8) = 3
      NSIGMA(9) = 12
      NSIGMA(10)= 0
C
      NDECAL = 0
      IF (NOTELA.GE.3) GO TO 100
C
C  CALCUL DES CONTRAINTES ELEMENTAIRES AU BARYCENTRE
C  -------------------------------------------------
C
C     -- DEUXIEME PARTIE DU TABLEAU
      SIGMAE(1) =-(X(1)+X(2)+X(3))/9. + 4.*(X(4)+X(5)+X(6))/9.
      SIGMAE(2) =-(Y(1)+Y(2)+Y(3))/9. + 4.*(Y(4)+Y(5)+Y(6))/9.
C
C     -- TROISIEME PARTIE DU TABLEAU
C
C  CALCUL DE DFINV  L INVERSE DE DF
C
      DFINV(1,1,1) =  Y31 + 4.D0 * Y54
      DFINV(2,1,1) = -X31 - 4.D0 * X54
      DFINV(1,2,1) = -Y21 + 4.D0 * Y65
      DFINV(2,2,1) =  X21 - 4.D0 * X65
      DELTA = DFINV(1,1,1)*DFINV(2,2,1) - DFINV(1,2,1)*DFINV(2,1,1)
      DO 11 J=1,6
         E(J) = ES(J) /  DELTA
   11 CONTINUE
C
C  IPOINT = 1      CALCUL AU BARYCENTRE
C  IPOINT = 2,3,4  CALCUL AUX TROIS SOMMETS
C
      IPOINT = 1
      GO TO 102
  100 CONTINUE
      IPOINT = 2
C
C  CALCUL DES CONTRAINTES ELEMENTAIRES AUX TROIS SOMMETS
C  -----------------------------------------------------
C
C     -- PREMIERE PARTIE DU TABLEAU
C
      NSIGMA(3) = 16
      NSIGMA(6) =  3
C
C     -- DEUXIEME PARTIE DU TABLEAU
C
      SIGMAE(1) = X(1)
      SIGMAE(2) = Y(1)
      SIGMAE(3) = X(2)
      SIGMAE(4) = Y(2)
      SIGMAE(5) = X(3)
      SIGMAE(6) = Y(3)
C
C     -- TROISIEME PARTIE DU TABLEAU
C
C  CALCUL DES TROIS DFINV  L INVERSE DES TROIS DF
C
      DO 20 I=1,2
      DO 20 J=1,2
      DO 20 K=1,4
       DFINV(I,J,K) = 0.D+00
   20 CONTINUE
C
      DFINV(1,1,2) =  Y63 + 3.D0 * Y61
      DFINV(2,1,2) = -X63 - 3.D0 * X61
      DFINV(1,2,2) = -Y42 - 3.D0 * Y41
      DFINV(2,2,2) =  X42 + 3.D0 * X41
      DFINV(1,1,3) = -Y31 + 4.D0 * Y54
      DFINV(2,1,3) =  X31 - 4.D0 * X54
      DFINV(1,2,3) = +Y41 + 3.D0 * Y42
      DFINV(2,2,3) = -X41 - 3.D0 * X42
      DFINV(1,1,4) = -Y61 - 3.D0 * Y63
      DFINV(2,1,4) =  X61 + 3.D0 * X63
      DFINV(1,2,4) =  Y21 + 4.D0 * Y65
      DFINV(2,2,4) = -X21 - 4.D0 * X65
C
  103 CONTINUE
C
      DELTA = DFINV(1,1,IPOINT) * DFINV(2,2,IPOINT)
     +      - DFINV(1,2,IPOINT) * DFINV(2,1,IPOINT)
      DO 101 J=1,6
      E(J)  = ES(J) / DELTA
  101 CONTINUE
C
  102 CONTINUE
C
C  CALCUL DE DFINV*DP
C
      DO 13 I=1,2
         DO 13  J=1,6
            S = 0.D+00
            DO 12 L=1,2
               S = S + DFINV(I,L,IPOINT)*DP(L,J,IPOINT)
   12       CONTINUE
         DFIDP(I,J) = S
   13 CONTINUE
C
C   CALCUL DE E*D
C
      I1 = 1
      I2 = 2
      I3 = 4
      I4 = 4
      I5 = 5
      I6 = 6
      IBLOC = 1
      GO TO 15
   14 CONTINUE
C
      I1 = 4
      I2 = 5
      I3 = 6
      I4 = 2
      I5 = 3
      I6 = 5
      IBLOC = 2
C
   15 CONTINUE
      ED(1) = E(I1)
      ED(2) = E(I2)
      ED(3) = E(I3)
      ED(4) = E(I4)
      ED(5) = E(I5)
      ED(6) = E(I6)
C
C  CALCUL DE ED * DFIDP PAR BLOC
C
      DO 17 J=1,6
         DO 17 I=1,3
            S = 0.D+00
            DO 16 L=1,2
               KK = 3 * (L-1) + I
               S = S + ED(KK)*DFIDP(L,J)
   16       CONTINUE
            EDFP(I,J) = S
   17 CONTINUE
C
C  CALCUL DE DSIGMA
C   1.  GESTION DES 2 BLOCS
C   2.  PASSAGE AU RANGEMENT PAR D.L.
C
      DO 18 J=1,6
         DO 18 I=1,3
            J1 = J
            IF ( IBLOC .EQ. 2) J1 = J + 6
            KK = 3 * ( IJT(J1) -1 ) + I +  NDECAL
            DSIGMA(KK) = EDFP(I,J)
   18 CONTINUE
      GO TO (14,19),IBLOC
   19 CONTINUE
      IF (IPOINT.EQ.1) GO TO 104
      IF (IPOINT.EQ.4) GO TO 104
      IPOINT = IPOINT + 1
      NDECAL = NDECAL + 36
      GO TO 103
  104 CONTINUE
      END
