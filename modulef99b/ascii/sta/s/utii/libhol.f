      SUBROUTINE LIBHOL (HOL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER HOL,ICHAR4
      EXTERNAL ICHAR4
      CHARACTER*4 CAR
      INTEGER LCAR
      CALL LIBCAL(CAR,LCAR)
      HOL=ICHAR4(CAR)
      END
