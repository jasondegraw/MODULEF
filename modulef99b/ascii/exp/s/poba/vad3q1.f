      SUBROUTINE VAD3Q1(NBPOLY,NPI,NPIS,POIDS,POL,DPOL,POISS,POLS,DPOLS)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         SOUS PROGRAMME VAD3Q1
C         ---------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  CALCUL EN DOUBLE PRECISION DES VALEURS NECESSAIRES A L'
C   ---     HEXAEDRE Q1 DROIT ( F. I. GAUSS ) .  ELASTICITE .
C   EN SORTIE  :
C   ---------
C   POIDS  : COMME SON NOM L INDIQUE
C   POL    : VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C   DPOL   : IDEM POUR LES DERIVEES DES POLYNOMES
C   POISS,POLS,DPOLS : MEMES CHOSES POUR LES FACES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  :  PL GEORGE  . INRIA .  1983
C  ..................................................................
      DOUBLE PRECISION POIDS(*),POL(8,*),DPOL(3,8,*),POISS(*),POLS(4,*),
     +                 DPOLS(2,4,*),COEFF(2,2,2,8),COEFS(2,2,4),
     +                 DPX(8,8),DPY(8,8),DPZ(8,8),DPXS(4,4),DPYS(4,4),
     +                 COOR(3,8),XP(2),X,Y,Z
      INTEGER DEGP1
      DATA COEFF/  1.D+00 , -1.D+00 , -1.D+00 ,  1.D+00 ,
     +            -1.D+00 ,  1.D+00 ,  1.D+00 , -1.D+00 ,
     +             0.D+00 ,  1.D+00 ,  0.D+00 , -1.D+00 ,
     +             0.D+00 , -1.D+00 ,  0.D+00 ,  1.D+00 ,
     +             0.D+00 ,  0.D+00 ,  0.D+00 ,  1.D+00 ,
     +             0.D+00 ,  0.D+00 ,  0.D+00 , -1.D+00 ,
     +             0.D+00 ,  0.D+00 ,  1.D+00 , -1.D+00 ,
     +             0.D+00 ,  0.D+00 , -1.D+00 ,  1.D+00 ,
     +             0.D+00 ,  0.D+00 ,  0.D+00 ,  0.D+00 ,
     +             1.D+00 , -1.D+00 , -1.D+00 ,  1.D+00 ,
     +             0.D+00 ,  0.D+00 ,  0.D+00 ,  0.D+00 ,
     +             0.D+00 ,  1.D+00 ,  0.D+00 , -1.D+00 ,
     +             0.D+00 ,  0.D+00 ,  0.D+00 ,  0.D+00 ,
     +             0.D+00 ,  0.D+00 ,  0.D+00 ,  1.D+00 ,
     +             0.D+00 ,  0.D+00 ,  0.D+00 ,  0.D+00 ,
     +             0.D+00 ,  0.D+00 ,  1.D+00 , -1.D+00 /
      DATA COEFS/1.D+00 , -1.D+00 , -1.D+00 ,  1.D+00 ,
     +           0.D+00 ,  1.D+00 ,  0.D+00 , -1.D+00 ,
     +           0.D+00 ,  0.D+00 ,  0.D+00 ,  1.D+00 ,
     +           0.D+00 ,  0.D+00 ,  1.D+00 , -1.D+00 /
C
C  ------  LES POIDS  ------
C
      DO 1 J=1,NPIS
         POISS(J) = 0.25D+00
    1 CONTINUE
      DO 2 J=1,NPI
         POIDS(J) = 0.125D+00
    2 CONTINUE
C
C  ------ LES POINTS D INTEGRATION ----------
C
      XP(1) = 0.5D+00 / DSQRT( 3.D+00 )
      XP(2) = 0.5D+00 + XP(1)
      XP(1) = 0.5D+00 - XP(1)
C
      K = 0
      DO 3 J=1,2
         DO 3 I=1,2
            K = K + 1
            COOR(1,K) = XP(I)
            COOR(2,K) = XP(J)
    3 CONTINUE
      DO 31 J=1,4
         COOR(1,J+4) = COOR(1,J)
         COOR(2,J+4) = COOR(2,J)
   31 CONTINUE
      DO 4 J=1,4
         COOR(3,J)   = XP(1)
         COOR(3,J+4) = XP(2)
    4 CONTINUE
C
C  ------ LES VALEURS DES POLYNOMES  ------
C
      DEGP1 = 2
      DO 6 I=1,NBPOLY
         DO 5 K=1,NPI
            X = COOR(1,K)
            Y = COOR(2,K)
            Z = COOR(3,K)
            CALL PN3DVA(DEGP1,COEFF(1,1,1,I),X,Y,Z,POL(I,K))
    5    CONTINUE
    6 CONTINUE
C
C  ------ LES VALEURS DES DERIVEES  ------
C
      DO 7 I=1,NBPOLY
         NDER = 1
         CALL PN3DDE(NDER,DEGP1,COEFF(1,1,1,I),DPX(1,I))
         NDER= 2
         CALL PN3DDE(NDER,DEGP1,COEFF(1,1,1,I),DPY(1,I))
         NDER= 3
         CALL PN3DDE(NDER,DEGP1,COEFF(1,1,1,I),DPZ(1,I))
    7 CONTINUE
      DO 9 I=1,NBPOLY
         DO 8 K=1,NPI
            X = COOR(1,K)
            Y = COOR(2,K)
            Z = COOR(3,K)
            CALL PN3DVA(DEGP1,DPX(1,I),X,Y,Z,DPOL(1,I,K))
            CALL PN3DVA(DEGP1,DPY(1,I),X,Y,Z,DPOL(2,I,K))
            CALL PN3DVA(DEGP1,DPZ(1,I),X,Y,Z,DPOL(3,I,K))
    8    CONTINUE
    9 CONTINUE
C
C  ------ LES VALEURS DES POLYNOMES  ------
C
      DEGP1 = 2
      NBPOLS = 4
      DO 11 I=1,NBPOLS
         DO 10 K=1,NPIS
            X = COOR(1,K)
            Y = COOR(2,K)
            CALL PN2DVA(DEGP1,COEFS(1,1,I),X,Y,POLS(I,K))
   10    CONTINUE
   11 CONTINUE
C
C  ------ LES VALEURS DES DERIVEES  ------
C
      DO 12 I=1,NBPOLS
         NDER = 1
         CALL PN2DDE(NDER,DEGP1,COEFS(1,1,I),DPXS(1,I))
         NDER= 2
         CALL PN2DDE(NDER,DEGP1,COEFS(1,1,I),DPYS(1,I))
   12 CONTINUE
      DO 14 I=1,NBPOLS
         DO 13 K=1,NPIS
            X = COOR(1,K)
            Y = COOR(2,K)
            CALL PN2DVA(DEGP1,DPXS(1,I),X,Y,DPOLS(1,I,K))
            CALL PN2DVA(DEGP1,DPYS(1,I),X,Y,DPOLS(2,I,K))
   13    CONTINUE
   14 CONTINUE
      END
