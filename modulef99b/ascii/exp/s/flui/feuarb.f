      SUBROUTINE FEUARB (M,IFEUIL,IARFE)
C PROGRAMMEUR : HECHT INRIA
C             : CARDOT INRIA 1985
C ******************************************************
      DIMENSION M(*)
      IDEB=M(IFEUIL)+1
      IFIN=M(IFEUIL+1)
      IARFE=0
      NBARC=0
      DO 10 I=IDEB,IFIN
       IF(M(I).EQ.0) GOTO 10
       IF(NBARC.EQ.0) THEN
        IARFE=M(I)
        NBARC=1
       ELSE
        IARFE=0
        RETURN
       END IF
   10  CONTINUE
      END
