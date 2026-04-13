      SUBROUTINE VADAQ1(NBPOLY,NPI,POIDS,POL,DPOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         SOUS PROGRAMME VADAQ1
C         ---------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  CALCUL EN DOUBLE PRECISION DES VALEURS NECESSAIRES AU
C   ---     QUADRANGLE LAGRANGE DE DEGRE 1 AXISYMETRIQUE .  ELASTICITE .
C   EN SORTIE  :
C   ---------
C   POIDS  : COMME SON NOM L INDIQUE
C   POL    : VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C   DPOL   : IDEM POUR LES DERIVEES DES POLYNOMES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  :  PL GEORGE  . INRIA .  1984
C  ..................................................................
      DOUBLE PRECISION POIDS(*),POL(4,*),DPOL(2,4,*),QUQ1(2,2,4),
     +                 COO1(2),COOR(2,4),X,Y,DPX(4,4),DPY(4,4)
      INTEGER DEGP1
      DATA    QUQ1 /  1D0 , -1D0 , -1D0 ,  1D0 ,
     +                0D0 ,  1D0 ,  0D0 , -1D0 ,
     +                0D0 ,  0D0 ,  0D0 ,  1D0 ,
     +                0D0 ,  0D0 ,  1D0 , -1D0 /
C
C  ------  LES POIDS  ------
C
      DO 1 J=1,4
         POIDS( J ) = 0.25000D0
    1 CONTINUE
C
C  ------ LES POINTS D INTEGRATION  ------
C
      COO1(1) = 0.500D0 * ( 1.D0 - 1.D0 / SQRT(3.D0) )
      COO1(2) = 0.500D0 * ( 1.D0 + 1.D0 / SQRT(3.D0) )
C
      DO 2 I=1,4
         COOR(1,I) = COO1(1)
         COOR(2,I) = COO1(1)
    2 CONTINUE
      COOR(1,2) = COO1(2)
      COOR(1,3) = COO1(2)
      COOR(2,3) = COO1(2)
      COOR(2,4) = COO1(2)
C
C  ------ LES VALEURS DES POLYNOMES  ------
C
      DEGP1 = 2
      DO 6 I=1,NBPOLY
         DO 5 K=1,NPI
            X = COOR(1,K)
            Y = COOR(2,K)
            CALL PN2DVA(DEGP1,QUQ1(1,1,I),X,Y,POL(I,K))
    5    CONTINUE
    6 CONTINUE
C
C  ------ LES VALEURS DES DERIVEES  ------
C
      DO 7 I=1,NBPOLY
         NDER = 1
         CALL PN2DDE(NDER,DEGP1,QUQ1(1,1,I),DPX(1,I))
         NDER= 2
         CALL PN2DDE(NDER,DEGP1,QUQ1(1,1,I),DPY(1,I))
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
