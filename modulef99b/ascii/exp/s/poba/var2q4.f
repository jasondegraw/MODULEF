      SUBROUTINE VAR2Q4(NBPOLY,NPI,POIDS,POL,DPOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         SOUS PROGRAMME VAR2Q4
C         ---------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  CALCUL  DES VALEURS NECESSAIRES AU
C   ---     QUADRANGLE LAGRANGE DE DEGRE 2 .
C   EN SORTIE  :
C   ---------
C   POIDS  : COMME SON NOM L INDIQUE
C   POL    : VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C   DPOL   : IDEM POUR LES DERIVEES DES POLYNOMES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  :  B CARDOT  . INRIA .  07.85
C  ..................................................................
C
      DIMENSION POIDS(*),POL(9,*),DPOL(2,9,*),QUQ2(3,3,9),
     +                 POID1(3),COO1(3),COOR(2,9),DPX(9,9),
     +                 DPY(9,9)
      INTEGER DEGP1
      DATA    QUQ2 /
     +      1.0 , -3.0 ,  2.0 , -3.0 ,  9.0 , -6.0 ,  2.0 , -6.0 , 4.0 ,
     +      0.0 , -1.0 ,  2.0 ,  0.0 ,  3.0 , -6.0 ,  0.0 , -2.0 , 4.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  0.0 ,  1.0 , -2.0 ,  0.0 , -2.0 , 4.0 ,
     +      0.0 ,  0.0 ,  0.0 , -1.0 ,  3.0 , -2.0 ,  2.0 , -6.0 , 4.0 ,
     +      0.0 ,  4.0 , -4.0 ,  0.0 ,-12.0 , 12.0 ,  0.0 ,  8.0 ,-8.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  0.0 , -4.0 ,  8.0 ,  0.0 ,  4.0 ,-8.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  0.0 , -4.0 ,  4.0 ,  0.0 ,  8.0 ,-8.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  4.0 ,-12.0 ,  8.0 , -4.0 , 12.0 ,-8.0 ,
     +      0.0 ,  0.0 ,  0.0 ,  0.0 , 16.0 ,-16.0 ,  0.0 ,-16.0 ,16.0 /
C
C  ------  LES POIDS  ------
C
      POID1(1) = 5. / 18.
      POID1(2) = 8./ 18.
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
      COO1(1) = SQRT( 3. / 5. ) / 2.
      COO1(2) = 0.5
      COO1(3) = 0.5 + COO1(1)
      COO1(1) = 0.5 - COO1(1)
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
            CALL PN2RVA(DEGP1,QUQ2(1,1,I),X,Y,POL(I,K))
    5    CONTINUE
    6 CONTINUE
C
C  ------ LES VALEURS DES DERIVEES  ------
C
      DO 7 I=1,NBPOLY
         NDER = 1
         CALL PN2RDE(NDER,DEGP1,QUQ2(1,1,I),DPX(1,I))
         NDER= 2
         CALL PN2RDE(NDER,DEGP1,QUQ2(1,1,I),DPY(1,I))
    7 CONTINUE
      DO 9 I=1,NBPOLY
         DO 8 K=1,NPI
            X = COOR(1,K)
            Y = COOR(2,K)
            CALL PN2RVA(DEGP1,DPX(1,I),X,Y,DPOL(1,I,K))
            CALL PN2RVA(DEGP1,DPY(1,I),X,Y,DPOL(2,I,K))
    8    CONTINUE
    9 CONTINUE
      END
