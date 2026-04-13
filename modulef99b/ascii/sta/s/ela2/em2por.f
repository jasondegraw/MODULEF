      SUBROUTINE EM2POR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SUR,LSUR,AE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DE LA MATRICE DE MASSE ELEMENTAIRE DE L'ELEMENT
C  ---   SEGM 2POR ( POUTRE U,V,TETA )
C  PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC EMXDOC
C  ----------
C  SUR(1,2,3) = MASSE LINEIQUE DU SEGMENT , INERTIE , SECTION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : J VAZEILLES (CEBTP) . D LEROY  PL GEORGE INRIA
C  ...................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION SUR(*),AE(*),XI,DEN,AL,S,AM,AML,CA,SA,C2,S2,CS,
     +                 XX,YY,AMLL,A,A1,A7,R1,R2,R3,R4,R5,R6,EPS
      COMMON/THELA0/I,INDICS,K,L,CA,SA,C2,S2,CS,AL,NNW(1008)
      DATA A/0.33333333333333333D0/
      DATA R1,R2,R3,R4,R5,R6/0.3714285714285714D0,0.0523809523809524D0,
     +                       0.0095238095238095D0,0.1285714285714286D0,
     +                       0.0309523809523809D0,0.00714285714285714D0/
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC  = 1
      NMMAST = 21*NBREMO
      IF(NOCAL-1) 1,1,2
    1 NINDI = 1
      LSUR  = 3*NBREMO
      RETURN
C
    2 DEN = SUR(1)
      S   = SUR(3)
      IF(INDICS-1) 3,4,4
    3 XX = DBLE(X(2))-DBLE(X(1))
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
    4 AM   = DEN*S*AL
      AML  = AM*AL
      AMLL = AML*AL
C
      AE(1)  =   AM*A
      AE(3)  =   AM*R1
      AE(5)  =   AML*R2
      AE(6)  =   AMLL*R3
      AE(7)  =   AE(1)/2.D00
      AE(10) =   AE(1)
      AE(12) =   AM*R4
      AE(13) =   AML*R5
      AE(15) =   AE(3)
      AE(17) = - AE(13)
      AE(18) = - AMLL*R6
      AE(20) = - AE(5)
      AE(21) =   AE(6)
C BLOC 1-1
      A1    =   AE(1)
      AE(1) =   AE(1)*C2+AE(3)*S2
      AE(2) =   (A1-AE(3))*CS
      AE(3) =   A1*S2+AE(3)*C2
      AE(4) = - AE(5)*SA
      AE(5) =   AE(5)*CA
C BLOC 2-1.
      A7     =   AE(7)
      AE(7)  =   AE(7)*C2+AE(12)*S2
      AE(8)  =   (A7-AE(12))*CS
      AE(9)  = - AE(13)*SA
      AE(11) =   AE(8)
      AE(12) =   A7*S2+AE(12)*C2
      AE(13) =   AE(13)*CA
      AE(16) =   AE(17)*SA
C.. ERREUR DECELE PAR L.B. 1992 (LMMS ANCIENNEMENT LMMC JUSSIEU PARIS)
C.. AVANT: AE(17) = - AE(17)*CA
      AE(17) =  AE(17)*CA
C BLOC 2-2.
      AE(10) =   AE(1)
      AE(14) =   AE(2)
      AE(19) = - AE(4)
      AE(15) =   AE(3)
      AE(20) = - AE(5)
      END
