      SUBROUTINE  INITAD(A,B,N,K,I,NINIT)
C **********************************************************************
C                            INITAD
C **********************************************************************
C  VERSION DOUBLE PRECISION
C  SI NINIT=0  PLACE LE TABLEAU B A PARTIR DE I DANS LE TABLEAU
C   A(N,N)            SI NINIT=1  OPERATION  INVERSE
      DOUBLE PRECISION B,A
      DIMENSION B(*),A(N,*)
      II=I
      DO 1 I1=1,N
      DO 1 J1=1,K
       IF(NINIT)  2,2,3
    2   A(I1,J1)=B(II)
        GOTO 1
    3   B(II)=A(I1,J1)
    1   II=II+1
      END
