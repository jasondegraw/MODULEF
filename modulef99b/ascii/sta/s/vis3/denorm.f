      SUBROUTINE DENORM(U1,U2,N,XNI)
C ----------------------------------------------------------------------
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      DIMENSION U1(*),U2(*)
      DO 1 I=1,N
      U1(I)=U1(I)*XNI
    1 U2(I)=U2(I)*XNI
      END
