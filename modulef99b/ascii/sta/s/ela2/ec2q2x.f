      SUBROUTINE EC2Q2X(NBPOL,NPI,POIDS,POL,DP,NOTEL,NDSDE,X,Y,SUR,IJT,
     +                  NSIGMA,SIGMAE,DSIGMA)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CONTRAINTES ELEMENTAIRES DE L ELEMENT QUAD 2Q2C
C  ---
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :      PL GEORGE . INRIA .
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),DSIGMA(48),ED,EDFP,DFINV,DFIDP,DP(2,8,*),
     +                 C,E,ES,DELTA,F11,F12,F21,F22,DELT5,S
      DIMENSION NSIGMA(10),SIGMAE(2),IJT(*),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,DELTA(9),F11(9),F12(9),
     +              F21(9),F22(9),ES(6),E(6),ED(6),DFINV(2,2),EDFP(3,8),
     +              DFIDP(2,8),NXX(806)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      IF ( INDICS ) 1,1,3
C
C  ----- CALCUL DE DELT5 = DELTA(5)  -----
C
    1 CONTINUE
         F11(5) = 0.D0
         F12(5) = 0.D0
         F21(5) = 0.D0
         F22(5) = 0.D0
         DO 2 I=1,NBPOL
            F11(5) = F11(5) + DP(1,I,5) * X(I)
            F12(5) = F12(5) + DP(2,I,5) * X(I)
            F21(5) = F21(5) + DP(1,I,5) * Y(I)
            F22(5) = F22(5) + DP(2,I,5) * Y(I)
    2   CONTINUE
        DELT5 = F11(5) * F22(5) - F12(5) * F21(5)
        GO TO 4
    3 CONTINUE
      DELT5 = DELTA(5)
    4 CONTINUE
      IF(INDICE) 5,5,10
    5 MOTEL = NOTEL(1)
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
      NSIGMA(9) = 16
      NSIGMA(10)= 0
C     -- DEUXIEME PARTIE DU TABLEAU
      SIGMAE(1)=-(X(1)+X(2)+X(3)+X(4))/4. + (X(5)+X(6)+X(7)+X(8))/2.
      SIGMAE(2)=-(Y(1)+Y(2)+Y(3)+Y(4))/4. + (Y(5)+Y(6)+Y(7)+Y(8))/2.
C
C     -- TROISIEME PARTIE DU TABLEAU
C
C ----  CALCUL DE DFINV  L INVERSE DE DF  -----
C
       DFINV(1,1) =   F22(5)
       DFINV(2,1) = - F12(5)
       DFINV(1,2) = - F21(5)
       DFINV(2,2) =   F11(5)
C
C  CALCUL DE DFINV*DP
C
      DO 13 I=1,2
         DO 13  J=1,NBPOL
            S = 0.D+00
            DO 12 L=1,2
               S = S + DFINV(I,L)*DP(L,J,5)
   12       CONTINUE
         DFIDP(I,J) = S / DELT5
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
      DO 17 J=1,NBPOL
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
      DO 18 J=1,NBPOL
         DO 18 I=1,3
            J1 = J
            IF ( IBLOC .EQ. 2) J1 = J + 8
            KK = 3 * ( IJT(J1) -1 ) + I 
            DSIGMA(KK) = EDFP(I,J)
   18 CONTINUE
      GO TO (14,19),IBLOC
   19 CONTINUE
      END
