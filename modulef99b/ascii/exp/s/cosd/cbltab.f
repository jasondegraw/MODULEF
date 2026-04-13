      SUBROUTINE CBLTAB(ITA,DITA,TAE5,DTAE5,NBREMO,NMMAS,L1,L2)
C >>>>>>>>>>>>>>>>>>>>>>>>>>>>
C .....................................................................
C
C ......................................................................
C
C    CALCUL DE COMBINAISONS LINEAIRES DE 2 VECTEURS SIMPLE OU
C   DOUBLE PRECISION
C
C ......................................................................
      DOUBLE PRECISION DITA,DTAE5,L1,L2
      REAL ITA,LL1,LL2
      DIMENSION ITA(*),DITA(*),TAE5(*),DTAE5(*)
      GO TO (1,2),NBREMO
C
C SIMPLE PRECISION
C
    1 LL1=L1
      LL2=L2
      DO 3 I=1,NMMAS
        ITA(I+NMMAS)=LL1*ITA(I)+LL2*TAE5(I)
    3 CONTINUE
      RETURN
    2  CONTINUE
      DO 4 I=1,NMMAS
        DITA(I+NMMAS)=L1*DITA(I)+L2*DTAE5(I)
    4 CONTINUE
      END
