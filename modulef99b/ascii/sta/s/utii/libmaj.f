      SUBROUTINE LIBMAJ (CAR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE   - LECTURE D'UNE  CHAINE DE CARACTERES
C     LA CHAINE EST ENSUITE RENDUE EN MAJUSCULE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) CAR, MAJUSC*1
      INTEGER LCAR
      CALL LIBCAL(CAR,LCAR)
C      DO 7 I = 1 , LEN(CAR)
      DO 7 I = 1 , LCAR
         CAR(I:I) = MAJUSC(CAR(I:I))
    7 CONTINUE
      END
