      SUBROUTINE EM2BAR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SUR,LSUR,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE MASSE ELEMENTAIRE DE L'ELEMENT
C  ---   SEGM 2BAR ( BARRE ARTICULEE U,V )
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SUR(1,2) = MASSE LINEIQUE DU SEGMENT , SECTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : B. ROUSSELET UNIVERSITE DE NICE ET INRIA 1986
C  ...................................................................
      REAL X(2),Y(2)
      DOUBLE PRECISION SUR(2),AE(10),DEN,AL,S,AM,CA,SA,C2,S2,CS,
     +                 XX,YY,A,EPS
      COMMON/THELA0/I,INDICS,K,L,CA,SA,C2,S2,CS,AL,NNW(1008)
      DATA A/0.33333333333333333D0/
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC  = 1
      NMMAST = 10*NBREMO
C
      IF(NOCAL.EQ.1) THEN
         NINDI = 1
         LSUR  = 2*NBREMO
      ELSE
C
      DEN = SUR(1)
      S   = SUR(2)
C
      IF(INDICS.NE.1) THEN
      XX = DBLE(X(2))-DBLE(X(1))
      YY = DBLE(Y(2))-DBLE(Y(1))
      AL = SQRT(XX*XX+YY*YY)
      CA = XX / AL
      SA = YY / AL
      EPS = 1.D-03
      IF(DABS(CA).LT.EPS) CA=0.D00
      IF(DABS(SA).LT.EPS) SA=0.D00
      C2 = CA*CA
      S2 = SA*SA
      CS = CA*SA
      INDICS = 1
      ENDIF
C
      AM   = DEN*S*AL
C
      AE(1) = AM*C2*A
      AE(2) = AM*CS*A
      AE(3) = AM*S2*A
      AE(4) = AE(1)/2.D00
      AE(5) = AE(2)/2.D00
      AE(6) = AE(1)
      AE(7) = AE(2)/2.D00
      AE(8) = AE(3)/2.D00
      AE(9) = AE(2)
      AE(10)= AE(3)
C
      ENDIF
C
      END
