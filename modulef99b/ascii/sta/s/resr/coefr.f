       SUBROUTINE COEFR(X1,V,Y1,Z,N)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      SP COEFR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION Z
       DIMENSION X1(*),V(*)
      Z=0
      DO 1 J=1,N
      Z=Z+X1(J)*V(J)
    1 CONTINUE
      Z=Z/Y1
      END
