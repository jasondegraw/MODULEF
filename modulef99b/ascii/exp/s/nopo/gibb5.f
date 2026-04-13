      SUBROUTINE GIBB5(STK1,STK2,X1,X2,NDEG)
C ----------------------------------------------------------------------
C BUT DU SP:
C ----------
C  GIBB5 RANGE LES ELEMENTS DE STK2 SUIVANT L'ORDRE DECROISSANT ET LES S
C DANS STK1.
      INTEGER STK1,STK2,X1,X2,TEMP
      DIMENSION STK1(*),STK2(*)
      DIMENSION NDEG(*)
      IND=X2
   10 ITEST=0
      IND=IND-1
      IF(IND.LT.1) GO TO 30
      DO 20 I=1,IND
      J=I+1
      ISTK2=STK2(I)
      JSTK2=STK2(J)
      IF(NDEG(ISTK2).LE.NDEG(JSTK2)) GO TO 20
      ITEST=1
      TEMP=STK2(I)
      STK2(I)=STK2(J)
      STK2(J)=TEMP
   20 CONTINUE
      IF(ITEST.EQ.1) GO TO 10
   30 DO40 I=1,X2
      X1=X1+1
      STK1(X1)=STK2(I)
   40 CONTINUE
      END
