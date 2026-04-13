      SUBROUTINE ERREL2 (U1,U0,NOE,ERRLV2)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (E,A)
      REAL U1,U0
      DIMENSION U1(2,NOE),U0(2,NOE)
      ERR1=0.
      ERR2=0.
      ERR0=0.
      A1=0.
      A2=0.
      A0=0.
      DO 10 I=1,NOE
        DO 10 J=1,2
          A=ABS(U1(J,I)-U0(J,I))
          ERR1=ERR1+A
          ERR2=ERR2+A*A
          ERR0=MAX(ERR0,A)
          A1=A1+ABS(U1(J,I))
          A2=A2+U1(J,I)*U1(J,I)
          A3=ABS(U1(J,I))
          A0=MAX(A0,A3)
          U0(J,I)=U1(J,I)
   10  CONTINUE
       IF(A0.LT.1.E-20) RETURN
       A2=SQRT(A2)
       ERR2=SQRT(ERR2)
       ERRLV1=ERR1/A1
       ERRLV2=ERR2/A2
       ERRLV0=ERR0/A0
       PRINT 100 ,ERR1,ERRLV1,ERR2,ERRLV2,ERR0,ERRLV0
  100  FORMAT( ' ERREUR L1 :',G15.9,' ERREUR RELATIVE L1 :',G15.9/
     +         ' ERREUR L2 :',G15.9,' ERREUR RELATIVE L2 :',G15.9/
     +         ' ERREUR L00:',G15.9,' ERREUR RELATIVE L00:',G15.9)
       END
