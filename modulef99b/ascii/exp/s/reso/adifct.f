      SUBROUTINE ADIFCT(B1,C1,A1,NN,N,A,B,C)
C   *******************************************************************
C                  SUBROUTINE ADIFCT
C
C   BUT:  FACTORIZATION D UNE MATRICE TRIDIAGONALE
C   ---   POUR LE MODULE ADIMFE
C
C   *******************************************************************
C   PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  MARS 1986
C   *******************************************************************
      DIMENSION   A(*),B(*),C(*),A1(*),B1(*),C1(*)
      DO 2 J=1,NN
      IR=(J-1)*(N+1)
      B(IR+1)=1./B1(IR+1)
      A(IR+1)=0.
      C(IR+1)=B(IR+1)*C1(IR+1)
      DO 1 I=2,N
      A(IR+I)=A1(IR+I)
      B(IR+I)=1./(B1(IR+I)-A1(IR+I)*C(IR+I-1))
      C(IR+I)=B(IR+I)*C1(IR+I)
    1 CONTINUE
      B(IR+N+1)=1./(B1(IR+N+1)-A1(IR+N+1)*C(IR+N))
      A(IR+N+1)=A1(IR+N+1)
      C(IR+N+1)=0.
    2 CONTINUE
      END
