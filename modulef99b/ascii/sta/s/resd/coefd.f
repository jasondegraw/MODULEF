      SUBROUTINE COEFD(X1,V,Y1,Z,N)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      SP COEFD
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION Z,X1,V,Y1
      DIMENSION X1(*),V(*)
      Z=0.D0
            DO 1 J=1,N
            Z=Z+X1(J)*V(J)
    1       CONTINUE
      Z=Z/Y1
      END
