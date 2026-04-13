      SUBROUTINE ECACQH(M,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFM,LSURFM,SURFF,LSURFF,NOPTIO,NOREF,NDSM,
     +                  ICNTR1,CNTR2,CNTR3)
C  ********************************************************************
C  BUT : CALCUL DES CONTRAINTES ELEMENTAIRES DE L'ELEMENT SEGM ACQH
C  ---
C  PARAMETRES : VOIR BROCHURE 95 DU PROGRAMME DE DOC ECXDOC
C  ********************************************************************
C  PROGRAMMEUR : I. BENMARIEM                    LAL    1986
C  ********************************************************************
      REAL X(*),Y(*)
      DOUBLE PRECISION A,B,C,D,E,F,CA,SA,CS,C2,S2,AL,PI,XX,YY,SURFF(*),
     +                 SURFM(*),R,S,PB,PBP,PBS,CNTR3(24),CHBAS(6,6),
     +                 CNT1(4,6),CNT2(4,6),QB(6,3),QBP(6,3),QBS(6,3)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,II,IPOL,CA,SA,CS,C2,
     +              S2,AL,PB(6,3),PBP(6,3),PBS(6,3),A,B,C,D,E,F,
     +              NWW(886)
      DIMENSION M(*),NOREF(*),ICNTR1(10),CNTR2(2)
      DATA PI/3.1415927D00/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 12 + 24*NBREMO
      IF (NOPTIO .EQ. 3  .OR.  NOPTIO .EQ. 4) 
     1       NMMAST = NMMAST + 4*NBREMO*NDSM
      IF (NOPTIO .EQ. 2  .OR.  NOPTIO .EQ. 3) 
     1       NMMAST = NMMAST + 8*NBREMO
C
C ON A PRIS NDLTH(NBRE DE DEGRES DE LIBERTE DE L'ELEMENT THERMIQUE
C CORRESPONDANT) = 2
C
      NSTOC = -1
      NPS = 1
      IF (NOCAL.LE.1)THEN
         NINDI = 1
         IF (NOTEL .GT. 0) THEN
           LSURFM = 3*NBREMO
         ELSE
           LSURFM = 6*NBREMO
         ENDIF
         IF (NOPTIO .EQ. 2  .OR.  NOPTIO .EQ. 3) 
     1       LSURFM = LSURFM + NBREMO
         LSURFF = 10*NBREMO*NDSM
      IF (NOPTIO .EQ. 3  .OR.  NOPTIO .EQ. 4) 
     1       LSURFF = LSURFF + 8*NBREMO*NDSM
         RETURN
      END IF
C
      IF (INDICS.LE.0) THEN
         XX = DBLE(X(2))-DBLE(X(1))
         YY = DBLE(Y(2))-DBLE(Y(1))
         AL = DSQRT(XX*XX+YY*YY)
         CA = -YY/AL
         SA = XX/AL
         C2 = CA**2
         S2 = SA**2
         CS = CA*SA
         INDICS=1
      END IF
      IF (INDICA.LE.0) THEN
        IF (NOTEL .GT. 0) THEN
           A = SURFM(1)*SURFM(3)/(1.D0 - SURFM(2)**2)
           B = SURFM(2)*A
           C = A
           D = A*SURFM(3)**2/12.D0
           E = D*SURFM(2)
           F = D
        ELSE
           A = SURFM(1)
           B = SURFM(2)
           C = SURFM(3)
           D = SURFM(4)
           E = SURFM(5)
           F = SURFM(6)
        END IF
        INDICA=1
      END IF
C
C LA CONTRAINTE N'EST CALCULEE QU'AU POINT DE GAUSS MILIEU
C CECI POURRAIT ETRE MODIFIE EN CHANGEANT LA VALEUR DE NPS
C ET EN REPRENANT LE CALCUL DES QB,QBP,QBS
C
      DO 10 K=1,NPS
        S = 0.5D0
        R = DBLE(X(1)) + S*SA*AL
        R = DABS(R)
        QB(1,K) = 1.D0 - S
        QB(2,K) = 1.D0 - 3*S**2 + 2*S**3
        QB(3,K) = AL*(S - 2*S**2 + S**3)
        QB(4,K) = S
        QB(5,K) = 3*S**2 - 2*S**3
        QB(6,K) = AL*(- S**2 + S**3)
C
        QBP(1,K) = - 1.D0/AL
        QBP(2,K) = (- 6*S + 6*S**2)/AL
        QBP(3,K) = 1.D0 - 4*S + 3*S**2
        QBP(4,K) = 1.D0/AL
        QBP(5,K) = (6*S - 6*S**2)/AL
        QBP(6,K) = - 2*S + 3*S**2
C
        QBS(1,K) = 0.D0
        QBS(2,K) = (- 6.D0 + 12*S)/AL**2
        QBS(3,K) = (- 4.D0 + 6*S)/AL
        QBS(4,K) = 0.D0
        QBS(5,K) = (6.D0 - 12*S)/AL**2
        QBS(6,K) = (- 2.D0 + 6*S)/AL
   10 CONTINUE
C
C   LE TABLEAU ICNTR1(10)
C   ---------------------
      IASIT2 = 10
      IASIT3 = IASIT2 + 2*NPS
      ICNTR1(1) = 1
      ICNTR1(2) = IASIT2
      ICNTR1(3) = IASIT3
      ICNTR1(4) = 2
      ICNTR1(5) = 2
      ICNTR1(6) = NPS
      ICNTR1(7) = NTYTA
      ICNTR1(8) = 4
      ICNTR1(9) = 6
      ICNTR1(10) = NOPTIO
C
C   LE TABLEAU CNTR2 COORDONNEES DES POINTS DE CALCUL
C   -------------------------------------------------
      DO 20 K=1,NPS
        CNTR2( 2*(K-1) + 1) = (X(1) + X(2))/2
        CNTR2( 2*(K-1) + 2) = (Y(1) + Y(2))/2
C
C   LE TABLEAU CNTR3 DES CONTAINTES
C   -------------------------------
        KK =  24*(K-1)
        CNT1(1,1) = A*QBP(1,K) + B*SA*QB(1,K)/R
        CNT1(2,1) = B*QBP(1,K) + C*SA*QB(1,K)/R
        CNT1(3,1) = 0.D0
        CNT1(4,1) = 0.D0
        CNT1(1,2) = B*CA*QB(2,K)/R
        CNT1(2,2) = C*CA*QB(2,K)/R
        CNT1(3,2) =  D*QBS(2,K) + E*SA*QBP(2,K)/R
        CNT1(4,2) =  E*QBS(2,K) + F*SA*QBP(2,K)/R
        CNT1(1,3) = B*CA*QB(3,K)/R
        CNT1(2,3) = C*CA*QB(3,K)/R
        CNT1(3,3) =  D*QBS(3,K) + E*SA*QBP(3,K)/R
        CNT1(4,3) =  E*QBS(3,K) + F*SA*QBP(3,K)/R
        CNT1(1,4) = A*QBP(4,K) + B*SA*QB(4,K)/R
        CNT1(2,4) = B*QBP(4,K) + C*SA*QB(4,K)/R
        CNT1(3,4) = 0.D0
        CNT1(4,4) = 0.D0
        CNT1(1,5) = B*CA*QB(5,K)/R
        CNT1(2,5) = C*CA*QB(5,K)/R
        CNT1(3,5) =  D*QBS(5,K) + E*SA*QBP(5,K)/R
        CNT1(4,5) =  E*QBS(5,K) + F*SA*QBP(5,K)/R
        CNT1(1,6) = B*CA*QB(6,K)/R
        CNT1(2,6) = C*CA*QB(6,K)/R
        CNT1(3,6) =  D*QBS(6,K) + E*SA*QBP(6,K)/R
        CNT1(4,6) =  E*QBS(6,K) + F*SA*QBP(6,K)/R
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
        CALL AB0D(4,6,6,CNT1,CHBAS,CNT2)
C
        DO 30 J=1,6
          DO 40 I=1,4
            CNTR3(KK + 4*(J-1) + I) = CNT2(I,J)
   40     CONTINUE
   30   CONTINUE
   20 CONTINUE
      END
