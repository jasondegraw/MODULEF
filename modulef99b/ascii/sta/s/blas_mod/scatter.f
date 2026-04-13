      SUBROUTINE SCATTER (N,A,INDEX,B)
      INTEGER N,INDEX(N),I
      REAL A(*),B(N)
      DO 10 I=1,N
       A(INDEX(I))=B(I)
10    CONTINUE
      END
