      SUBROUTINE INITFD(A,B,N,K,I,NINIT,LB4)
C **********************************************************************
C                            INITFD
C **********************************************************************
C  VERSION DOUBLE PRECISION
C  SI NINIT=0  PLACE LE TABLEAU B A PARTIR DE I DANS LE TABLEAU
C   A(N,K)            SI NINIT=1  OPERATION  INVERSE
C  SI I>LB4 RETOUR A DEREH1(NON DEBORDEMENT DU TABLEAU B)
C PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
      DOUBLE PRECISION A,B
      DIMENSION B(*),A(N,*)
      II=I
      DO 1 I1=1,N
      DO 1 J1=1,K
       IF(NINIT)  2,2,3
    2   A(I1,J1)=B(II)
        GOTO 4
    3   B(II)=A(I1,J1)
    4    IF(II .EQ. LB4) RETURN
    1   II=II+1
      END
