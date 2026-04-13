      SUBROUTINE EC2BAR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SUR,LSUR,
     +NSIGMA,XSIGMA,DSIGMA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DESCONTRAINTES POUR
C  ---    SEGM 2BAR  ( BARRE ARTICULEE U,V )
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SUR(1,2)  :  MODULE DE YOUNG,SECTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. ROUSSELET UNIVERSITE DE NICE ET INRIA 1986
C  ...................................................................
      REAL X(2),Y(2)
      DIMENSION NSIGMA(10),XSIGMA(2)
      DOUBLE PRECISION SUR(2),DSIGMA(4),YM,AL,S,COT,SOT,
     +                 C2,S2,CS,USAL,AA,XX,YY,EPS
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,C2,S2,CS,AL,NWW(1008)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 12 + 4*NBREMO
      NSTOC  = -1
C
      IF(NOCAL.EQ.1) THEN
C
         NINDI = 1
         LSUR  = 2*NBREMO
C
      ELSE
C
       IF(INDICS.NE.1) THEN
C
       XX = DBLE(X(2))-DBLE(X(1))
       YY = DBLE(Y(2))-DBLE(Y(1))
       AL  = DSQRT(XX*XX+YY*YY)
       COT = XX/AL
       SOT = YY/AL
       EPS = 1.D-03
       IF(DABS(COT).LT.EPS) COT = 0.D00
       IF(DABS(SOT).LT.EPS) SOT = 0.D00
       C2 = COT*COT
       S2 = SOT*SOT
       CS = SOT*COT
       INDICS = 1
C
       ENDIF
C
C   CALCUL DES CONTRAINTES ELEMENTAIRES
C --- PREMIERE PARTIE DU TABLEAU
       NSIGMA(1)= 1
       NSIGMA(2)= 10
       NSIGMA(3)= 12
       NSIGMA(4)= 2
       NSIGMA(5)= 2
       NSIGMA(6)= 1
       NSIGMA(7)= NTYTA
       NSIGMA(8)= 1
       NSIGMA(9)= 4
       NSIGMA(10)= 0
C --- DEUXIEME PARTIE DU TABLEAU
       XSIGMA(1)= (X(1)+X(2))/2.D00
       XSIGMA(2)= (Y(1)+Y(2))/2.D00
C --- TROISIEME PARTIE DU TABLEAU
       YM = SUR(1)
       S  = SUR(2)
       USAL  = 1.D0/AL
       AA = YM*S*USAL
C
       DSIGMA(1)= -AA*COT
       DSIGMA(2)= -DSIGMA(1)
       DSIGMA(3)= -AA*SOT
       DSIGMA(4)= -DSIGMA(3)
C
C
      ENDIF
      WRITE(6,1000) (DSIGMA(I),I=1,4)
 1000 FORMAT(1X,4D12.5/'COEFFICIENTS DE DSIGMA .......')
      END
