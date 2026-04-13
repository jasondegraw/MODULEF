       INTEGER FUNCTION RCPNT1 (N,X,C,I,COEF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SUBROUTINE DE RCPNTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  F.HECHT INRIA  MAI 1986
C  ...................................................................
       REAL X(2,N),C(N,*),COEF
       K = 1
       DO 10 J=1,N
          K = K * (INT((C(J,I)-X(1,J))*COEF)+1)
   10  CONTINUE
       RCPNT1 = K
       END
