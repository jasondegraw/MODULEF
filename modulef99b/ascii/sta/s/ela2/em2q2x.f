      SUBROUTINE EM2Q2X(NBPOL,NPI,POIDS,POL,DP,NOTEL,NDSDE,X,Y,SUR,
     +                  IJT,AE)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MASSE ELEMENTAIRE DE L ELEMENT QUAD 2Q2C
C  ---
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :     PL GEORGE  .INRIA.
C  ....................................................................
      DOUBLE PRECISION SUR(*),AE(*),POIDS(*),POL(8,*),DELTA,
     +                 F11,F12,F21,F22,DP(2,8,*)
      DIMENSION IJT(*),X(*),Y(*),NOTEL(*)
      COMMON/THELA0/IN1,INDICS,IN3,IN4,DELTA(9),F11(9),F12(9),F21(9),
     +              F22(9),NXX(930)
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
C
C    -----   CALCUL DE AE(.)  -----
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         LONG = 1
         Z    = 0.
         XX = -(X(1)+X(2)+X(3)+X(4)) / 4. + (X(5)+X(6)+X(7)+X(8)) / 2.
         YY = -(Y(1)+Y(2)+Y(3)+Y(4)) / 4. + (Y(5)+Y(6)+Y(7)+Y(8)) / 2.
         CALL SPROTC(NDSDE,XX,YY,Z,LONG,LONG,SUR)
      END IF
      IDEC = 0
      JDEC = 0
      DO 11 IBLOC=1,2
         DO 10 J=1,NBPOL
            IFIN = J
            DO 10  I=1,IFIN
               I1 = IDEC + I
               J1 = JDEC + J
               IF( IJT(I1) .GT. IJT(J1) ) GO TO 7
               KK = IJT(J1) * ( IJT(J1) -1 ) / 2 + IJT(I1)
               GO TO 8
    7          KK = IJT(I1) * ( IJT(I1) -1 ) / 2 + IJT(J1)
    8          CONTINUE
               DO 9 K=1,NPI
                  AE(KK) = AE(KK) + POL(I,K) * POL(J,K) * DELTA(K)
     +                            * SUR(1) * POIDS(K)
    9          CONTINUE
   10    CONTINUE
         IDEC = NBPOL
         JDEC = NBPOL
   11 CONTINUE
      END
