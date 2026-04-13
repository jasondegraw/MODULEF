      INTEGER FUNCTION LIBHCD(STRING,L)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE - TROUVER UN HASH-CODE D'UNE CHAINE STRING
C     DE LONGUEUR L COMPRISE ENTRE 0 ET 255
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER L,H,I
      CHARACTER*1 STRING(L)
      H = L
      DO 1 I=1,L
    1  H = H + ICHAR(STRING(I))
      LIBHCD = MOD(H,255)
      END
