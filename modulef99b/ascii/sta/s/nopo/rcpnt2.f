       SUBROUTINE RCPNT2 (N,X,C,I,CAS,NBCAS,COEF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SUBROUTINE DE RCPNTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  F.HECHT INRIA   MAI 1986
C  ...................................................................
       INTEGER CAS(N**2)
       REAL X(2,N),C(N,*),COEF
       NBCAS = 1
C       K = 1
       CAS(1) = 1
       DO 30 J=1,N
          I1 = INT((C(J,I)-X(1,J))*COEF-.25) + 1
          I2 = INT((C(J,I)-X(1,J))*COEF+.25) + 1
          IF ( I1 .NE. I2 ) THEN
             DO 10 K=1,NBCAS
                CAS(K+NBCAS) = CAS(K)*I2
                CAS(K      ) = CAS(K)*I1
   10        CONTINUE
             NBCAS = NBCAS + NBCAS
          ELSE
             DO 20 K=1,NBCAS
                CAS(K) = CAS(K)*I1
   20        CONTINUE
          ENDIF
   30  CONTINUE
       END
