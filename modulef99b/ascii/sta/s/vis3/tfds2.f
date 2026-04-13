      SUBROUTINE TFDS2(C,DC,N)
C ---------------------------------------------------------------------
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      DIMENSION C(2,*),DC(2,*)
      DOUBLE PRECISION DC
      DO 1 I=1,N
      C(1,I)=DC(1,I)
    1 C(2,I)=DC(2,I)
      END
