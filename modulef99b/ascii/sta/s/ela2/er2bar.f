      SUBROUTINE ER2BAR(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SUR,
     +     LSUR,AE)  
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR
C  ---    SEGM 2BAR  ( BARRE U,V )
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SUR(1,2)  :  MODULE DE YOUNG,SECTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. ROUSSELET UNIVERSITE DE NICE ET INRIA 1986
C  ...................................................................
      REAL X(2),Y(2)
      DOUBLE PRECISION SUR(2),AE(10),YM,AL,S,COT,SOT,
     +                 C2,S2,CS,USAL,AA,XX,YY,EPS
      COMMON/THELA0/I,INDICS,K,L,COT,SOT,C2,S2,CS,AL,NWW(1008)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 10*NBREMO
      NSTOC  = 1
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
       YM = SUR(1)
       S  = SUR(2)
       USAL  = 1.D0/AL
       AA = YM*S*USAL
C
       AE(1) =   AA*C2
       AE(2) =   AA*CS
       AE(3) =   AA*S2
       AE(4) =  - AE(1)
       AE(5) =  - AE(2)
       AE(6) =    AE(1)
       AE(7)  = - AE(2)
       AE(8)  = - AE(3)
       AE(9)  =   AE(2)
       AE(10) =   AE(3)
C
C
      ENDIF
      END
