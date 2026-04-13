      SUBROUTINE INISE2(T11,T12,T21,T22,T31,T32,SE2)
C   CALCUL DES VALEURS DES FCTS DE BASE DEPLACEMENTS
C   AUX POINTS D'INTEGRATION NUMERIQUE
C         (FORMULE A 4 POINTS)
C
      DOUBLE PRECISION T11,T12,T21,T22,T31,T32,SE2,X
      DIMENSION SE2(9,2,*)
      X=1./24.
      DO 1 I=1,9
      DO 1 J=1,2
      DO 1 K=1,4
    1 SE2(I,J,K)=0.D0
      SE2(1,1,1)=X
      SE2(1,1,4)=1./8.-2*X*(T11*T11+T31*T31)
      SE2(1,2,4)=-2*X*(T11*T12+T31*T32)
      SE2(2,1,4)=SE2(1,2,4)
      SE2(2,2,1)=X
      SE2(2,2,4)=1./8.-2*X*(T12*T12+T32*T32)
      SE2(3,1,2)=X
      SE2(3,1,4)=1./8.-2*X*(T11*T11+T21*T21)
      SE2(3,2,4)=-2*X*(T11*T12+T21*T22)
      SE2(4,1,4)=SE2(3,2,4)
      SE2(4,2,2)=X
      SE2(4,2,4)=1./8.-2*X*(T12*T12+T22*T22)
      SE2(5,1,3)=X
      SE2(5,1,4)=1./8.-2*X*(T21*T21+T31*T31)
      SE2(5,2,4)=-2*X*(T21*T22+T31*T32)
      SE2(6,1,4)=SE2(5,2,4)
      SE2(6,2,3)=X
      SE2(6,2,4)=1./8.-2*X*(T22*T22+T32*T32)
      SE2(7,1,4)=T11/6.
      SE2(7,2,4)=T12/6.
      SE2(8,1,4)=T21/6.
      SE2(8,2,4)=T22/6.
      SE2(9,1,4)=T31/6.
      SE2(9,2,4)=T32/6.
      END
