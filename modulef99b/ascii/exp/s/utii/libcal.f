      SUBROUTINE LIBCAL(CAR,INTEG)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER INTEG
      REAL X
      DOUBLE PRECISION D
      CHARACTER CAR*(*)
      LOGICAL LGQ
      CALL LIBLEC(0,INTEG,X,D,LGQ,CAR)
      END
