      SUBROUTINE EMACQH(M,NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFM,
     +           LSURFM,AE)
C  ********************************************************************
C  BUT : CALCUL DE LA MATRICE DE MASSE ELEMENTAIRE DE L'ELEMENT
C  ---   SEGM ACQH
C  PARAMETRES : VOIR BROCHURE 95 DU PROGRAMME DE DOC EMXDOC
C  ----------
C  ********************************************************************
C  PROGRAMMEUR : I. BENMARIEM                      LAL 1986
C  ********************************************************************
      DIMENSION M(*)
      REAL X(*),Y(*)
      DOUBLE PRECISION SURFM(*),AE(*),A,B,C,D,E,F,CA,SA,C2,S2,CS,AL,PI,
     +                 XX,YY,R,S,PB,PBP,PBS,
     +                 CHBAS(6,6),MA(21),MASSE(21),GAUSS(3),COEF(3)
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
      NSTOC=1
      NMMAST= 21*NBREMO
      IF(NOCAL.LE.1) THEN
         NINDI=1
         LSURFM=2*NBREMO
         RETURN
      END IF
C
      IF ( INDICS.LE.0 ) THEN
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
C CALCUL DES POLYNOMES DE BASE AUX POINTS DE GAUSS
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
C  DERIVEES PREMIERES
C
           PBP(1,K) = - 1.D0/AL
           PBP(2,K) = (- 6*S + 6*S**2)/AL
           PBP(3,K) = 1.D0 - 4*S + 3*S**2
           PBP(4,K) = 1.D0/AL
           PBP(5,K) = (6*S - 6*S**2)/AL
           PBP(6,K) = - 2*S + 3*S**2
C
C  DERIVEES SECONDES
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
      CALL AZEROD(21,1,1,MASSE)
      DO 40 K=1,3
        S = GAUSS(K)
        R = DBLE(X(1)) + S*SA*AL
        R = DABS(R)
C
        MA(1) = PB(1,K)**2*R
        MA(2) = 0.D0
        MA(3) = PB(2,K)**2*R
        MA(4) = 0.D0
        MA(5) = PB(2,K)*PB(3,K)*R
        MA(6) = PB(3,K)**2*R
        MA(7) = PB(1,K)*PB(4,K)*R
        MA(8) = 0.D0
        MA(9) = 0.D0
        MA(10) = PB(4,K)**2*R
        MA(11) = 0.D0
        MA(12) = PB(2,K)*PB(5,K)*R
        MA(13) = PB(3,K)*PB(5,K)*R
        MA(14) = 0.D0
        MA(15) = PB(5,K)**2*R
        MA(16) = 0.D0
        MA(17) = PB(2,K)*PB(6,K)*R
        MA(18) = PB(3,K)*PB(6,K)*R
        MA(19) = 0.D0
        MA(20) = PB(5,K)*PB(6,K)*R
        MA(21) = PB(6,K)**2*R
        DO 20 I=1,21
          MA(I) = MA(I)*COEF(K)
          MASSE(I) = MASSE(I) + MA(I)
   20   CONTINUE
   40 CONTINUE
C
C PASSAGE AU REPERE GLOBAL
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
      CALL TABA0D(6,6,CHBAS,MASSE,AE)
      DO 30 I=1,21
        AE(I) = AE(I)*2*PI*AL*SURFM(1)*SURFM(2)
   30 CONTINUE
      END
