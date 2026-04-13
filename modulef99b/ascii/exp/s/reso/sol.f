      SUBROUTINE SOL(IDISEG,X,PSI,NORD)
      DIMENSION X(*),PSI(*)
      DO 1 K=1,NORD
      IF(IDISEG) 2,2,3
    3 X(K)=-X(K)+PSI(K)
      GOTO 1
    2 X(K)=X(K)+PSI(K)
    1 CONTINUE
      END
