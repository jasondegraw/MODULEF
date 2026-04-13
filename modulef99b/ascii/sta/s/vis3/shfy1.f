      SUBROUTINE SHFY1(C,N)
C ----------------------------------------------------------------------
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      DIMENSION C(2,*)
      YMAX=-1.E+36
      DO 1 I=1,N
      YMAX=AMAX1(YMAX,C(2,I))
    1 CONTINUE
C SHIFT Y-YMAX --> ORIGINE EN YMAX
      DO 2 I=1,N
    2 C(2,I)=C(2,I)-YMAX
      END
