      SUBROUTINE ANGLE5(I,J,ANGV,ANGI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ON CALCULE L'ANGLE INTERIEUR ANGI(J) AU SOMMET  J
C  ...................................................................
      DIMENSION ANGV(*),ANGI(*)
      DOUBLE PRECISION PI,DPI
      DATA PI,DPI/3.1415926535897932,6.28318530715864/
C
      TETA = ANGV(I) + PI - ANGV(J)
      IF ( TETA .LT. 0. ) TETA = TETA + DPI
      IF ( TETA .GT. DPI) TETA = TETA - DPI
      IF ( ABS(TETA) .LT. 1.E-05 ) TETA = DPI
      ANGI(J) = TETA
      END
