      SUBROUTINE ZBORN(Z,NX,NY,Z1,Z2)
C ----------------------------------------------------------------------
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      DIMENSION Z(NX,NY)
      Z1=1.E+30
      Z2=-Z1
      DO 1 I=1,NX
      DO 1 J=1,NY
      XZ=Z(I,J)
      Z1=MIN(Z1,XZ)
      Z2=MAX(Z2,XZ)
    1 CONTINUE
      END
