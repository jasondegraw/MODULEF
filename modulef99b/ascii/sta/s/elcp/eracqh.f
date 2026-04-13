      SUBROUTINE ERACQH(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFM,LSURFM,AE)
C  ********************************************************************
C  BUT : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR DE
C  ---   L'ELEMENT SEGM ACQH
C  PARAMETRES : VOIR BROCHURE 95 DU PROGRAMME DE DOC ERXDOC
C  ----------
C  ********************************************************************
C  PROGRAMMEUR : I. BENMARIEM                    LAL    1986
C  ********************************************************************
      REAL X(*),Y(*)
      DIMENSION M(*)
      DOUBLE PRECISION SURFM(*),AE(*),A,B,C,D,E,F,CA,SA,C2,S2,CS,AL,PI,
     +                 XX,YY,R,S,PB,PBP,PBS,
     +                 CHBAS(6,6),RI(21),RIGID(21),GAUSS(3),COEF(3)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,II,IPOL,CA,SA,CS,C2,
     +              S2,AL,PB(6,3),PBP(6,3),PBS(6,3),A,B,C,D,E,F,
     +              NWW(886)
      DATA PI/3.1415927D00/
      DATA GAUSS/0.112701654434204,0.5,0.887298345565796/
      DATA COEF/0.277777791023254,0.444444447755814,0.277777791023254/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=21*NBREMO
      NSTOC=1
      IF(NOCAL.LE.1) THEN
         NINDI=1
         IF (NOTEL .GT. 0) THEN
            LSURFM = 3*NBREMO
         ELSE
            LSURFM = 6*NBREMO
         ENDIF
         RETURN
      END IF
C
      IF(INDICS.LE.0) THEN
         XX=DBLE(X(2))-DBLE(X(1))
         YY=DBLE(Y(2))-DBLE(Y(1))
         AL=DSQRT(XX*XX+YY*YY)
         CA=-YY/AL
         SA=XX/AL
         C2=CA*CA
         S2=SA*SA
         CS=CA*SA
         INDICS=1
      END IF
C
C POLYNOMES DE BASE AUX POINTS DE GAUSS
C
      IF (IPOL.LE.0) THEN
         DO 10 K=1,3
           S = GAUSS(K)
C
           PB(1,K) = 1.D0 - S
           PB(2,K) = 1.D0 - 3*S**2 + 2*S**3
           PB(3,K) = AL*(S - 2*S**2 + S**3)
           PB(4,K) = S
           PB(5,K) = 3*S**2 - 2*S**3
           PB(6,K) = AL*(- S**2 + S**3)
C
C DERIVEES PREMIERES
C
           PBP(1,K) = - 1.D0/AL
           PBP(2,K) = (- 6*S + 6*S**2)/AL
           PBP(3,K) = 1.D0 - 4*S + 3*S**2
           PBP(4,K) = 1.D0/AL
           PBP(5,K) = (6*S - 6*S**2)/AL
           PBP(6,K) = - 2*S + 3*S**2
C
C DERIVEES SECONDES
C
           PBS(1,K) = 0.D0
           PBS(2,K) = (- 6.D0 + 12*S)/AL**2
           PBS(3,K) = (- 4.D0 + 6*S)/AL
           PBS(4,K) = 0.D0
           PBS(5,K) = (6.D0 - 12*S)/AL**2
           PBS(6,K) = (- 2.D0 + 6*S)/AL
   10    CONTINUE
         IPOL=1
      END IF
C
      IF (INDICA.LE.0) THEN
         IF (NOTEL .GT.0 ) THEN
           A=SURFM(1)*SURFM(3)/(1.D0 - SURFM(2)**2)
           B=SURFM(2)*A
           C=A
           D=A*(SURFM(3)**2)/12.D0
           E=D*SURFM(2)
           F=D
         ELSE
           A=SURFM(1)
           B=SURFM(2)
           C=SURFM(3)
           D=SURFM(4)
           E=SURFM(5)
           F=SURFM(6)
         ENDIF
         INDICA=1
      END IF
C
      CALL AZEROD(21,1,1,RIGID)
      DO 40 K=1,3
        S = GAUSS(K)
        R = DBLE(X(1)) + S*SA*AL
        R = DABS(R)
        RI(1) = A*PBP(1,K)**2*R + 2*B*SA*PB(1,K)*PBP(1,K)
     +        + C*S2*PB(1,K)**2/R
        RI(2) = B*CA*PBP(1,K)*PB(2,K) + C*CS*PB(1,K)*PB(2,K)/R
        RI(3) = C*C2*PB(2,K)**2/R + D*PBS(2,K)**2*R
     +           + 2*E*SA*PBP(2,K)*PBS(2,K) + F*S2*PBP(2,K)**2/R
        RI(4) = B*CA*PBP(1,K)*PB(3,K) + C*CS*PB(1,K)*PB(3,K)/R
        RI(5) = C*C2*PB(2,K)*PB(3,K)/R + D*PBS(2,K)*PBS(3,K)*R
     +           + E*SA*(PBS(2,K)*PBP(3,K) + PBP(2,K)*PBS(3,K))
     +           + F*S2*PBP(2,K)*PBP(3,K)/R
        RI(6) = C*C2*PB(3,K)**2/R + D*PBS(3,K)**2*R
     +           + 2*E*SA*PBP(3,K)*PBS(3,K) + F*S2*PBP(3,K)**2/R
        RI(7) = A*PBP(1,K)*PBP(4,K)*R + C*S2*PB(1,K)*PB(4,K)/R
     +        + B*SA*(PBP(1,K)*PB(4,K) + PB(1,K)*PBP(4,K))
        RI(8) = B*CA*PBP(4,K)*PB(2,K) + C*CS*PB(2,K)*PB(4,K)/R
        RI(9) = B*CA*PBP(4,K)*PB(3,K) + C*CS*PB(3,K)*PB(4,K)/R
        RI(10) = A*PBP(4,K)**2*R + 2*B*SA*PB(4,K)*PBP(4,K)
     +         + C*S2*PB(4,K)**2/R
        RI(11) = B*CA*PBP(1,K)*PB(5,K) + C*CS*PB(1,K)*PB(5,K)/R
        RI(12) = C*C2*PB(2,K)*PB(5,K)/R + D*PBS(2,K)*PBS(5,K)*R
     +           + E*SA*(PBS(2,K)*PBP(5,K) + PBP(2,K)*PBS(5,K))
     +           + F*S2*PBP(2,K)*PBP(5,K)/R
        RI(13) = C*C2*PB(3,K)*PB(5,K)/R + D*PBS(3,K)*PBS(5,K)*R
     +           + E*SA*(PBS(3,K)*PBP(5,K) + PBP(3,K)*PBS(5,K))
     +           + F*S2*PBP(3,K)*PBP(5,K)/R
        RI(14) = B*CA*PBP(4,K)*PB(5,K) + C*CS*PB(4,K)*PB(5,K)/R
        RI(15) = C*C2*PB(5,K)**2/R + D*PBS(5,K)**2*R
     +           + 2*E*SA*PBP(5,K)*PBS(5,K) + F*S2*PBP(5,K)**2/R
        RI(16) = B*CA*PBP(1,K)*PB(6,K) + C*CS*PB(1,K)*PB(6,K)/R
        RI(17) = C*C2*PB(2,K)*PB(6,K)/R + D*PBS(2,K)*PBS(6,K)*R
     +           + E*SA*(PBS(2,K)*PBP(6,K) + PBP(2,K)*PBS(6,K))
     +           + F*S2*PBP(2,K)*PBP(6,K)/R
        RI(18) = C*C2*PB(3,K)*PB(6,K)/R + D*PBS(3,K)*PBS(6,K)*R
     +           + E*SA*(PBS(3,K)*PBP(6,K) + PBP(3,K)*PBS(6,K))
     +           + F*S2*PBP(3,K)*PBP(6,K)/R
        RI(19) = B*CA*PBP(4,K)*PB(6,K) + C*CS*PB(4,K)*PB(6,K)/R
        RI(20) = C*C2*PB(5,K)*PB(6,K)/R + D*PBS(5,K)*PBS(6,K)*R
     +           + E*SA*(PBS(5,K)*PBP(6,K) + PBP(5,K)*PBS(6,K))
     +           + F*S2*PBP(5,K)*PBP(6,K)/R
        RI(21) = C*C2*PB(6,K)**2/R + D*PBS(6,K)**2*R
     +           + 2*E*SA*PBP(6,K)*PBS(6,K) + F*S2*PBP(6,K)**2/R
C
        DO 20 I=1,21
          RI(I) = RI(I)*COEF(K)
          RIGID(I) = RIGID(I) + RI(I)
   20   CONTINUE
   40 CONTINUE
C
      CALL AZEROD(6,6,1,CHBAS)
      CHBAS(1,1) = SA
      CHBAS(2,1) = CA
      CHBAS(1,2) = - CA
      CHBAS(2,2) = SA
      CHBAS(3,3) = 1.D0
      CHBAS(4,4) = SA
      CHBAS(5,4) = CA
      CHBAS(4,5) = - CA
      CHBAS(5,5) = SA
      CHBAS(6,6) = 1.D0
C
      CALL TABA0D(6,6,CHBAS,RIGID,AE)
      DO 30 I=1,21
      AE(I) = AE(I)*2*PI*AL
   30 CONTINUE
      END
