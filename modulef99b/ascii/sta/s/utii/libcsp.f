      SUBROUTINE LIBCSP (C)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     FORMAT LIBRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMPLEX C
      REAL X,Y
      CALL LIBRSP(X)
      CALL LIBRSP(Y)
      C=CMPLX(X,Y)
      END
