      SUBROUTINE VADAP2(NBPOLY,NPI,POIDS,POL,DPOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  CALCUL EN DOUBLE PRECISION DES VALEURS NECESSAIRES AU
C   ---     TRIANGLE LAGRANGE DE DEGRE 2 AXISYMETRIQUE .  ELASTICITE .
C   EN SORTIE  :
C   ---------
C   POIDS  : COMME SON NOM L INDIQUE
C   POL    : VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C   DPOL   : IDEM POUR LES DERIVEES DES POLYNOMES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  :  PL GEORGE  . INRIA .  1984    F. BAY
C  ..................................................................
      DOUBLE PRECISION POIDS(*),POL(6,*),DPOL(2,6,*),QUP2(3,3,6),
     +                 COOR(2,7),X,Y,DPX(9,6),DPY(9,6),ALFA,BETA,
     +                 GAMMA,DELTA
      INTEGER DEGP1
      DATA    QUP2 /  1D0,-3D0, 2D0,-3D0, 4D0,0D0, 2D0,0D0,0D0,
     +                0D0,-1D0, 2D0, 0D0, 0D0,0D0, 0D0,0D0,0D0,
     +                0D0, 0D0, 0D0,-1D0, 0D0,0D0, 2D0,0D0,0D0,
     +                0D0, 4D0,-4D0, 0D0,-4D0,0D0, 0D0,0D0,0D0,
     +                0D0, 0D0, 0D0, 0D0, 4D0,0D0, 0D0,0D0,0D0,
     +                0D0, 0D0, 0D0, 4D0,-4D0,0D0,-4D0,0D0,0D0/
C
C  ------  LES POIDS  ------
C
      POIDS(1)  = 0.11250D0
      ALFA  = SQRT(15.D0)
      BETA  = ( 155.D0 - ALFA ) / 2400.D0
      GAMMA = ( 155.D0 + ALFA ) / 2400.D0
      DO 1 J=2,4
         POIDS(J)  = GAMMA
         POIDS(J+3)= BETA
    1 CONTINUE
C
C  ------ LES POINTS D INTEGRATION  ------
C
      BETA  = ( 6.D0 + ALFA ) / 21.D0
      GAMMA = ( 6.D0 - ALFA ) / 21.D0
      DELTA = ( 9.D0 + 2.D0 * ALFA ) / 21.D0
      ALFA  = ( 9.D0 - 2.D0 * ALFA ) / 21.D0
C
      DO 20 I=1,2
         COOR(I,1) = 1.D0 / 3.D0
         COOR(I,2) = BETA
         COOR(I,5) = GAMMA
   20 CONTINUE
C
      COOR(1,3) = BETA
      COOR(2,3) = ALFA
      COOR(1,4) = ALFA
      COOR(2,4) = BETA
      COOR(1,6) = GAMMA
      COOR(2,6) = DELTA
      COOR(1,7) = DELTA
      COOR(2,7) = GAMMA
C
C  ------ LES VALEURS DES POLYNOMES  ------
C
      DEGP1 = 3
      DO 6 I=1,NBPOLY
         DO 5 K=1,NPI
            X = COOR(1,K)
            Y = COOR(2,K)
            CALL PN2DVA(DEGP1,QUP2(1,1,I),X,Y,POL(I,K))
    5    CONTINUE
    6 CONTINUE
C
C  ------ LES VALEURS DES DERIVEES  ------
C
      DO 7 I=1,NBPOLY
         NDER = 1
         CALL PN2DDE(NDER,DEGP1,QUP2(1,1,I),DPX(1,I))
         NDER= 2
         CALL PN2DDE(NDER,DEGP1,QUP2(1,1,I),DPY(1,I))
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
