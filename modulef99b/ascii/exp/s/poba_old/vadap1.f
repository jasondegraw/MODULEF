      SUBROUTINE VADAP1(NBPOLY,NPI,POIDS,POL,DPOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         SOUS PROGRAMME VADAP1
C         ---------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  CALCUL EN DOUBLE PRECISION DES VALEURS NECESSAIRES AU
C   ---     TRIANGLE LAGRANGE DE DEGRE 1 AXISYMETRIQUE .  ELASTICITE .
C   EN SORTIE  :
C   ---------
C   POIDS  : COMME SON NOM L INDIQUE
C   POL    : VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C   DPOL   : IDEM POUR LES DERIVEES DES POLYNOMES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  :  PL GEORGE  . INRIA .  1984
C  ..................................................................
      DOUBLE PRECISION POIDS(*),POL(3,*),DPOL(2,3,*),QUQ1(2,2,3),
     +                 COOR(2,1),X,Y,DPX(4,3),DPY(4,3)
      INTEGER DEGP1
      DATA    QUQ1 /  1D0 , -1D0 , -1D0 ,  0D0 ,
     +                0D0 ,  1D0 ,  0D0 ,  0D0 ,
     +                0D0 ,  0D0 ,  1D0 ,  0D0 /
C
C  ------  LES POIDS  ------
C
      J = 1
      POIDS( J ) = 1D0 / 2D0
C
C  ------ LES POINTS D INTEGRATION  ------
C
      COOR(1,1) = 1.D0/3.D0
      COOR(2,1) = 1.D0/3.D0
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
