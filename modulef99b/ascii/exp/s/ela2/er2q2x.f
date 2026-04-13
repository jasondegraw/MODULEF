      SUBROUTINE ER2Q2X(NBPOL,NPI,POIDS,POL,DP,NOTEL,NDSDE,X,Y,SUR,IJT,
     +                  AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA RIGIDITE ELEMENTAIRE DE L ELEMENT QUAD 2Q2C
C  ---
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :    PL GEORGE  . INRIA .
C  ....................................................................
      DOUBLE PRECISION SUR(*),AE(*),DELTA,F11,F12,F21,F22,C,
     +                 E,ES,FDEDF,DFINV,AUX1,DP(2,8,*),POIDS(*)
      DIMENSION IJT(*),IBLT(3),JBLT(3),X(*),Y(*),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,DELTA(9),F11(9),F12(9),
     +              F21(9),F22(9),ES(6),E(6),FDEDF(4,9),DFINV(4,9),
     +              AUX1(64),NXX(634)
      DATA IBLT/ 0, 0, 8/
      DATA JBLT/ 0, 8, 8/
C
C    -----   CALCUL DE DELTA AUX NPI NOEUDS  -----
C     
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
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
      IF(INDICE) 6,6,11
    6 MOTEL = NOTEL(1)
      IF ( MOTEL .GT. 0 ) THEN
         MOTEL = MOD(MOTEL,20)
         IF ( MOTEL.GT.2 ) MOTEL = MOTEL- 2
      END IF
      LOPT = MOTEL
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XX = -(X(1)+X(2)+X(3)+X(4)) / 4. + (X(5)+X(6)+X(7)+X(8)) / 2.
         YY = -(Y(1)+Y(2)+Y(3)+Y(4)) / 4. + (Y(5)+Y(6)+Y(7)+Y(8)) / 2.
         Z  = 0.
         NCOMP = 1
         LONG  = 2
         IF ( NOTEL(1) .LE. 0 ) LONG = 6
         CALL SPELAS(NDSDE,XX,YY,Z,LONG,NCOMP,SUR)
      END IF
      CALL E72ELA(LOPT,SUR,E)
      INDICE = 1
      CALL TRTATA(E,ES,6*NBREMO)
   11 CONTINUE
C
C  ----       CALCUL DE DFINV :  INVERSE DE DF    ----
C
      DO 12 K=1,NPI
         DFINV(1,K) =   F22(K)
         DFINV(2,K) = - F12(K)
         DFINV(3,K) = - F21(K)
         DFINV(4,K) =   F11(K)
   12 CONTINUE
C
C  -----      COEFFICIENT DE LA MATRICE ELEMENTAIRE     -----
C
      IF ( NOTEL(1) .LE. 0 ) GO TO 18
C
C     BLOC  1,1 DE    TDF * TD * E * D * DF   (ISOTROPE)
C
      DO 13 J=1,NPI
         FDEDF(1,J) =   E(1) * DFINV(1,J) * DFINV(1,J)
     +               +  E(6) * DFINV(2,J) * DFINV(2,J)
         FDEDF(2,J) =   E(1) * DFINV(3,J) * DFINV(1,J)
     +               +  E(6) * DFINV(4,J) * DFINV(2,J)
         FDEDF(3,J) =   FDEDF(2,J)
         FDEDF(4,J) =   E(1) * DFINV(3,J) * DFINV(3,J)
     +               +  E(6) * DFINV(4,J) * DFINV(4,J)
   13 CONTINUE
      IBLOC = 1
      GO TO 23
C
C     BLOC  1,2
C
   14 CONTINUE
      DO 15 J=1,NPI
         FDEDF(1,J) =   (E(2) + E(6))  * DFINV(2,J) * DFINV(1,J)
         FDEDF(2,J) =  E(6) * DFINV(4,J) * DFINV(1,J)
     +              +  E(2) * DFINV(2,J) * DFINV(3,J)
         FDEDF(3,J) =  E(6) * DFINV(2,J) * DFINV(3,J)
     +              +  E(2) * DFINV(1,J) * DFINV(4,J)
         FDEDF(4,J) =   (E(2) + E(6))  * DFINV(4,J) * DFINV(3,J)
   15 CONTINUE
      IBLOC = 2
      GO TO 23
C
C     BLOC  2,2
C
   16 CONTINUE
      DO 17 J=1,NPI
         FDEDF(1,J) =  E(3) * DFINV(2,J) * DFINV(2,J)
     +              +  E(6) * DFINV(1,J) * DFINV(1,J)
         FDEDF(2,J) =  E(3) * DFINV(4,J) * DFINV(2,J)
     +              +  E(6) * DFINV(3,J) * DFINV(1,J)
         FDEDF(3,J) =  FDEDF(2,J)
         FDEDF(4,J) =  E(3) * DFINV(4,J) * DFINV(4,J)
     +              +  E(6) * DFINV(3,J) * DFINV(3,J)
   17 CONTINUE
      IBLOC = 3
      GO TO 23
C
C   CAS   ANISOTROPE
C
   18 CONTINUE
C
C     BLOC  1,1
C
      I1 = 1
      I2 = 4
      I3 = 4
      I4 = 6
      IBLOC = 1
      GO TO 21
   19 CONTINUE
C
C     BLOC  1,2
C
      I1 = 4
      I2 = 6
      I3 = 2
      I4 = 5
      IBLOC = 2
      GO TO 21
   20 CONTINUE
C
C     BLOC  2,2
C
      I1 = 6
      I2 = 5
      I3 = 5
      I4 = 3
      IBLOC = 3
C
   21 CONTINUE
      DO 22 J=1,NPI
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
   22 CONTINUE
   23 CONTINUE
C
C     CALCUL DE AE  ( CONTRIBUTION DU BLOC )
C      1.  GESTION DES BLOCS ( IBLOC )
C      2.  PASSAGE AU RANGEMENT PAR D.L. ( IJT )
C
      DO 30 KIN=1,NPI
         IF ( IBLOC .EQ. 2) GO TO 24
         CALL TABA2D(NBPOL,2,DP(1,1,KIN),FDEDF(1,KIN),AUX1)
         GO TO 25
   24    CONTINUE
         CALL TABA6D(NBPOL,2,DP(1,1,KIN),FDEDF(1,KIN),AUX1)
   25    CONTINUE
         DO 29 J=1,NBPOL
            IFIN = J
            IF ( IBLOC .EQ. 2 ) IFIN = NBPOL
            DO 28 I=1,IFIN
               I1 = IBLT(IBLOC) + I
               J1 = JBLT(IBLOC) + J
               IF ( IJT(I1) .GT. IJT(J1) ) GO TO 26
               KK = IJT(J1) * ( IJT(J1) -1 ) / 2  + IJT(I1)
               GO TO 27
   26          CONTINUE
               KK = IJT(I1) * ( IJT(I1) -1 ) / 2  + IJT(J1)
   27          CONTINUE
               IJ = J * ( J - 1) / 2 + I
               IF ( IBLOC .EQ. 2 ) IJ = 8 * ( J - 1 ) + I
               AE(KK) = AE(KK) + AUX1(IJ) * POIDS(KIN) / DELTA(KIN)
   28       CONTINUE
   29    CONTINUE
   30 CONTINUE
C
      IF ( IBLOC . EQ. 3) RETURN
      IF ( NOTEL(1) . LE. 0) GO TO 31
      GO TO (14,16),IBLOC
   31 GO TO (19,20),IBLOC
      END
