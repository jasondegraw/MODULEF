      SUBROUTINE ER2P2C(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,X,Y,
     +                  SUR,LSUR,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA RIGIDITE ELEMENTAIRE DE L ELEMENT TRIA 2P2C
C  ---
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : D LEROY .   PL GEORGE  . INRIA .
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE(*),X21,Y21,X31,Y31,X32,Y32,X41,Y41,
     +                 X42,Y42,X54,Y54,X61,Y61,X63,Y63,X65,Y65,C1,
     +                 DELT,C,E,ES,DELTA,DPX(3,6),DPY(3,6),FDEDF,DFINV
      DIMENSION IJT(12),IBLT(3),JBLT(3),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,X21,X31,Y21,Y31,X32,Y32,
     +              X41,Y41,X42,Y42,X54,Y54,X61,Y61,X63,Y63,X65,Y65,
     +              ES(6),E(6),DELTA(3),FDEDF(4,3),DFINV(4,3),MOTEL,
     +              MWW(905)
      DATA IJT/ 1, 3, 5, 7, 9, 11, 2, 4, 6, 8, 10, 12/
      DATA IBLT/ 0, 0, 6/
      DATA JBLT/ 0, 6, 6/
      DATA DPX/ -1.D0 ,  1.D0 , -1.D0 ,2*1.D0 , -1.D0 ,4*0.D0 , -2.D0 ,
     +           2.D0 ,  0.D0 ,2*2.D0 ,  0.D0 ,2*-2.D0/
      DATA DPY/ -1.D0 ,  1.D0 , -1.D0 ,3*0.D0 , -1.D0 ,2*1.D0 ,2*-2.D0,
     +           0.D0 ,2*2.D0 ,  0.D0 ,  2.D0 , -2.D0 ,  0.D0/
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NMMAST = 78*NBREMO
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
      X41  = DBLE(X(4)) - DBLE(X(1))
      Y41  = DBLE(Y(4)) - DBLE(Y(1))
      X42  = DBLE(X(4)) - DBLE(X(2))
      Y42  = DBLE(Y(4)) - DBLE(Y(2))
      X54  = DBLE(X(5)) - DBLE(X(4))
      Y54  = DBLE(Y(5)) - DBLE(Y(4))
      X61  = DBLE(X(6)) - DBLE(X(1))
      Y61  = DBLE(Y(6)) - DBLE(Y(1))
      X63  = DBLE(X(6)) - DBLE(X(3))
      Y63  = DBLE(Y(6)) - DBLE(Y(3))
      X65  = DBLE(X(6)) - DBLE(X(5))
      Y65  = DBLE(Y(6)) - DBLE(Y(5))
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
C  ----       CALCUL DE DFINV :  INVERSE DE DF    ----
C
      DFINV(1,1) = 2.D0 * Y54 + Y61 + Y63
      DFINV(1,2) = 2.D0 * Y54 - Y61 - Y63
      DFINV(1,3) =    Y31
C
      DFINV(2,1) =  - (2.D0 * X54 + X61 + X63)
      DFINV(2,2) =  - (2.D0 * X54 - X61 - X63)
      DFINV(2,3) =  - X31
C
      DFINV(3,1) =  - Y21
      DFINV(3,2) =  2.D0 * Y65 + Y41 + Y42
      DFINV(3,3) =  2.D0 * Y65 - Y41 - Y42
C
      DFINV(4,1) =    X21
      DFINV(4,2) =  - (2.D0 * X65 + X41 + X42)
      DFINV(4,3) =  - (2.D0 * X65 - X41 - X42)
C
      DO 11 J=1,3
         DELTA(J) = DFINV(4,J) * DFINV(1,J) - DFINV(3,J) * DFINV(2,J)
   11 CONTINUE
C
C  -----      COEFFICIENT DE LA MATRICE ELEMENTAIRE     -----
C
      IF ( NOTEL(1) .LE. 0 ) GO TO 17
C
C     BLOC  1,1 DE    TDF * TD * E * D * DF   (ISOTROPE)
C
      DO 12 J=1,3
         FDEDF(1,J) =   E(1) * DFINV(1,J) * DFINV(1,J)
     +               +  E(6) * DFINV(2,J) * DFINV(2,J)
         FDEDF(2,J) =   E(1) * DFINV(3,J) * DFINV(1,J)
     +               +  E(6) * DFINV(4,J) * DFINV(2,J)
         FDEDF(3,J) =   FDEDF(2,J)
         FDEDF(4,J) =   E(1) * DFINV(3,J) * DFINV(3,J)
     +               +  E(6) * DFINV(4,J) * DFINV(4,J)
   12 CONTINUE
      IBLOC = 1
      GO TO 22
C
C     BLOC  1,2
C
   13 CONTINUE
      DO 14 J=1,3
         FDEDF(1,J) =   (E(2) + E(6))  * DFINV(2,J) * DFINV(1,J)
         FDEDF(2,J) =  E(6) * DFINV(4,J) * DFINV(1,J)
     +              +  E(2) * DFINV(2,J) * DFINV(3,J)
         FDEDF(3,J) =  E(6) * DFINV(2,J) * DFINV(3,J)
     +              +  E(2) * DFINV(1,J) * DFINV(4,J)
         FDEDF(4,J) =   (E(2) + E(6))  * DFINV(4,J) * DFINV(3,J)
   14 CONTINUE
      IBLOC = 2
      GO TO 22
C
C     BLOC  2,2
C
   15 CONTINUE
      DO 16 J=1,3
         FDEDF(1,J) =  E(3) * DFINV(2,J) * DFINV(2,J)
     +              +  E(6) * DFINV(1,J) * DFINV(1,J)
         FDEDF(2,J) =  E(3) * DFINV(4,J) * DFINV(2,J)
     +              +  E(6) * DFINV(3,J) * DFINV(1,J)
         FDEDF(3,J) =  FDEDF(2,J)
         FDEDF(4,J) =  E(3) * DFINV(4,J) * DFINV(4,J)
     +              +  E(6) * DFINV(3,J) * DFINV(3,J)
   16 CONTINUE
      IBLOC = 3
      GO TO 22
C
C   CAS   ANISOTROPE
C
   17 CONTINUE
C
C     BLOC  1,1
C
      I1 = 1
      I2 = 4
      I3 = 4
      I4 = 6
      IBLOC = 1
      GO TO 20
   18 CONTINUE
C
C     BLOC  1,2
C
      I1 = 4
      I2 = 6
      I3 = 2
      I4 = 5
      IBLOC = 2
      GO TO 20
   19 CONTINUE
C
C     BLOC  2,2
C
      I1 = 6
      I2 = 5
      I3 = 5
      I4 = 3
      IBLOC = 3
C
   20 CONTINUE
      DO 21 J=1,3
         FDEDF(1,J) =   E(I1) * DFINV(1,J) * DFINV(1,J)
     +               +  E(I4) * DFINV(2,J) * DFINV(2,J)
     +               + (E(I2) + E(I3)) * DFINV(2,J) * DFINV(1,J)
         FDEDF(2,J) =   E(I1) * DFINV(3,J) * DFINV(1,J)
     +               +  E(I4) * DFINV(4,J) * DFINV(2,J)
     +               +  E(I2) * DFINV(4,J) * DFINV(1,J)
     +               +  E(I3) * DFINV(2,J) * DFINV(3,J)
         FDEDF(3,J) =   E(I1) * DFINV(3,J) * DFINV(1,J)
     +               +  E(I4) * DFINV(4,J) * DFINV(2,J)
     +               +  E(I3) * DFINV(4,J) * DFINV(1,J)
     +               +  E(I2) * DFINV(2,J) * DFINV(3,J)
         FDEDF(4,J) =   E(I4) * DFINV(4,J) * DFINV(4,J)
     +               +  E(I1) * DFINV(3,J) * DFINV(3,J)
     +               + (E(I2) + E(I3)) * DFINV(4,J) * DFINV(3,J)
   21 CONTINUE
   22 CONTINUE
C
C     CALCUL DE AE  ( CONTRIBUTION DU BLOC )
C      1.  GESTION DES BLOCS ( IBLOC )
C      2.  PASSAGE AU RANGEMENT PAR D.L. ( IJT )
C
      DO 27 J=1,6
         IFIN = J
         IF(IBLOC .EQ. 2) IFIN = 6
         DO 26 I=1,IFIN
            I1 = IBLT(IBLOC) + I
            J1 = JBLT(IBLOC) + J
            IF ( IJT(I1) .GT. IJT(J1) ) GO TO 23
            KK = IJT(J1) * ( IJT(J1) -1 ) / 2  + IJT(I1)
            GO TO 24
   23       CONTINUE
            KK = IJT(I1) * ( IJT(I1) -1 ) / 2  + IJT(J1)
   24       CONTINUE
            C = 0.D+00
            DO 25 KIN=1,3
               C1 =    FDEDF(1,KIN) * DPX(KIN,J) * DPX(KIN,I)
     +               + FDEDF(2,KIN) * DPX(KIN,J) * DPY(KIN,I)
     +               + FDEDF(3,KIN) * DPX(KIN,I) * DPY(KIN,J)
     +               + FDEDF(4,KIN) * DPY(KIN,I) * DPY(KIN,J)
               C = C + C1 / DELTA(KIN)
   25       CONTINUE
            AE(KK) = C / 6.D+00
   26    CONTINUE
   27 CONTINUE
C
      IF ( IBLOC . EQ. 3) RETURN
      IF ( NOTEL(1) . LE. 0) GO TO 28
      GO TO (13,15),IBLOC
   28 GO TO (18,19),IBLOC
      END
