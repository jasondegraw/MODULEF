      SUBROUTINE VAR2Q5(NBPOLY,NPI,POIDS,POL,DPOL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         SOUS PROGRAMME VAR2Q5
C         ---------------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  :  CALCUL EN SIMPLE PRECISION DES VALEURS NECESSAIRES AU
C   ---     QUADRANGLE LAGRANGE DE DEGRE 2 PRIME .  THERMIQUE .
C   EN SORTIE  :
C   ---------
C   POIDS  : COMME SON NOM L INDIQUE
C   POL    : VALEURS DES NBPOLY POLYNOMES DE BASE AUX NPI POINTS
C   DPOL   : IDEM POUR LES DERIVEES DES POLYNOMES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR  :  PL GEORGE  . INRIA .  OCTOBRE 82
C  ..................................................................
C
      DOUBLE PRECISION PPOIDS(9),PPOL(72),DDPOL(144)
      DIMENSION POIDS(*),POL(*),DPOL(*)
C
      CALL VAD2Q5(NBPOLY,NPI,PPOIDS,PPOL,DDPOL)
C
      DO 1 K=1,9
         POIDS(K) = SNGL( PPOIDS(K) )
    1 CONTINUE
      DO 2 I=1,72
         POL(I) = SNGL( PPOL(I) )
    2 CONTINUE
      DO 3 I=1,144
         DPOL(I) = SNGL( DDPOL(I) )
    3 CONTINUE
      END
