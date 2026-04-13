      SUBROUTINE GATHER (N,A,B,INDEX)
      INTEGER N,INDEX(N),I
      REAL A(N),B(*)
      DO 10 I=1,N
       A(I)=B(INDEX(I))
10    CONTINUE
      END
