      SUBROUTINE VAD2Q5(NBPOLY,NPI,POIDS,POL,DPOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         SOUS PROGRAMME VAD2Q5
C         ---------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  CALCUL EN DOUBLE PRECISION DES VALEURS NECESSAIRES AU
C   ---     QUADRANGLE LAGRANGE DE DEGRE 2 PRIME .  ELASTICITE .
C   EN SORTIE  :
C   ---------
C   POIDS  : COMME SON NOM L INDIQUE
C   POL    : VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C   DPOL   : IDEM POUR LES DERIVEES DES POLYNOMES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  :  PL GEORGE  . INRIA .  OCTOBRE 82
C  ..................................................................
C
      DOUBLE PRECISION POIDS(*),POL(8,*),DPOL(2,8,*),QUQ2(3,3,8),
     +                 POID1(3),COO1(3),COOR(2,9),X,Y,DPX(9,8),
     +                 DPY(9,8)
      INTEGER DEGP1
      DATA    QUQ2 /
     +      1D0 , -3D0 ,  2D0 , -3D0 ,  5D0 , -2D0 ,  2D0 , -2D0 , 0D0 ,
     +      0D0 , -1D0 ,  2D0 ,  0D0 , -1D0 , -2D0 ,  0D0 ,  2D0 , 0D0 ,
     +      0D0 ,  0D0 ,  0D0 ,  0D0 , -3D0 ,  2D0 ,  0D0 ,  2D0 , 0D0 ,
     +      0D0 ,  0D0 ,  0D0 , -1D0 , -1D0 ,  2D0 ,  2D0 , -2D0 , 0D0 ,
     +      0D0 ,  4D0 , -4D0 ,  0D0 , -4D0 ,  4D0 ,  0D0 ,  0D0 , 0D0 ,
     +      0D0 ,  0D0 ,  0D0 ,  0D0 ,  4D0 ,  0D0 ,  0D0 , -4D0 , 0D0 ,
     +      0D0 ,  0D0 ,  0D0 ,  0D0 ,  4D0 , -4D0 ,  0D0 ,  0D0 , 0D0 ,
     +      0D0 ,  0D0 ,  0D0 ,  4D0 , -4D0 ,  0D0 , -4D0 ,  4D0 , 0D0 /
C
C  ------  LES POIDS  ------
C
      POID1(1) = 5.D+00 / 18.D+00
      POID1(2) = 8.D+00 / 18.D+00
      POID1(3) = POID1(1)
C
      K = 0
      DO 2 I=1,3
         DO 1 J=1,3
            K = K + 1
            POIDS( K ) = POID1(I) * POID1(J)
    1    CONTINUE
    2 CONTINUE
C
C  ------ LES POINTS D INTEGRATION  ------
C
      COO1(1) = DSQRT( 3.D+00 / 5.D+00 ) / 2.D+00
      COO1(2) = 0.5D+00
      COO1(3) = 0.5D+00 + COO1(1)
      COO1(1) = 0.5D+00 - COO1(1)
C
      K = 0
      DO 4 I=1,3
         DO 3 J=1,3
            K = K + 1
            COOR(1,K) = COO1(J)
            COOR(2,K) = COO1(I)
    3   CONTINUE
    4 CONTINUE
C
C  ------ LES VALEURS DES POLYNOMES  ------
C
      DEGP1 = 3
      DO 6 I=1,NBPOLY
         DO 5 K=1,NPI
            X = COOR(1,K)
            Y = COOR(2,K)
            CALL PN2DVA(DEGP1,QUQ2(1,1,I),X,Y,POL(I,K))
    5    CONTINUE
    6 CONTINUE
C
C  ------ LES VALEURS DES DERIVEES  ------
C
      DO 7 I=1,NBPOLY
         NDER = 1
         CALL PN2DDE(NDER,DEGP1,QUQ2(1,1,I),DPX(1,I))
         NDER= 2
         CALL PN2DDE(NDER,DEGP1,QUQ2(1,1,I),DPY(1,I))
    7 CONTINUE
      DO 9 I=1,NBPOLY
         DO 8 K=1,NPI
            X = COOR(1,K)
            Y = COOR(2,K)
            CALL PN2DVA(DEGP1,DPX(1,I),X,Y,DPOL(1,I,K))
            CALL PN2DVA(DEGP1,DPY(1,I),X,Y,DPOL(2,I,K))
    8    CONTINUE
    9 CONTINUE
      END
