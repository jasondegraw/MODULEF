      SUBROUTINE TRCOA4(TYPE,NDIM,NP,POINTS,RNOP4E,DNOP4E,RNOP4S,DNOP4S)
C **********************************************************************
C
C  BUT:
C    RECUPERER DES COORDONNEES DE POINTS DANS UNE S.D. NOPO.
C
C  ENTREE:
C    TYPE = TYPE DES COORDONNEES (2:REEL, 5:DOUBLE PRECISION).
C    NDIM = DIMENSION DE L'ESPACE.
C    NP   = NOMBRE DE POINTS A TRAITER.
C    POUR I ENTRE 1 ET NP
C      POINTS(I) = INDICE DANS R(D)NOP4E DU POINT I DE R(D)NOP4S.
C    FIN POUR
C    R(D)NOP4E(1:NDIM,1:*) = COORDONNEES DES POINTS EN SIMPLE (DOUBLE)
C                            PRECISION.
C
C  SORTIE:
C    R(D)NOP4S(1:NDIM,1:*) = COORDONNEES DES POINTS POINTS(1:NP) EN
C                            SIMPLE (DOUBLE) PRECISION.
C
C **********************************************************************
C
C  PROGRAMMEURS: M. AUBOURG - E. MAROUBY - I.R.C.O.M. LIMOGES
C                TEL: 55 45 73 51 - JUIN 1987
C
C **********************************************************************
C
      INTEGER TYPE,NDIM,NP,POINTS(NP)
      REAL RNOP4E(NDIM,*)
      DOUBLE PRECISION DNOP4E(NDIM,*)
      REAL RNOP4S(NDIM,NP)
      DOUBLE PRECISION DNOP4S(NDIM,NP)
C
      INTEGER SIMPLE
      PARAMETER (SIMPLE=2)
C
      INTEGER POS,POE,I
C
      IF ( TYPE .EQ. SIMPLE ) THEN
        DO 200 POS = 1 , NP
          POE = POINTS(POS)
          DO 200 I = 1 , NDIM
            RNOP4S(I,POS) = RNOP4E(I,POE)
  200     CONTINUE
  100   CONTINUE
      ELSE
C
        DO 300 POS = 1 , NP
          POE = POINTS(POS)
          DO 400 I = 1 , NDIM
            DNOP4S(I,POS) = DNOP4E(I,POE)
  400     CONTINUE
  300   CONTINUE
      END IF
C
      END
