      SUBROUTINE GIBB7(SIZE,STPT,TT)
C ----------------------------------------------------------------------
C BUT DU SP:
C ----------
C  REORDONNE LES 2 TABLEAUX SIZE ET STPT SUIVANT L'ORDRE CROISSANT DES E
C DE SIZE.
      INTEGER TEMP,SIZE,XC,STPT,TT
      DIMENSION SIZE(*),STPT(*)
      COMMON/GIBBCC/ IDPTH,IDEG,XC
      TT=0
      IF(XC.EQ.0) RETURN
      TT=1
      IND=XC
   10 ITEST=0
      IND=IND-1
      IF(IND.LT.1) RETURN
      DO 20 I=1,IND
      J=I+1
      IF(SIZE(I).GE.SIZE(J)) GO TO 20
      ITEST=1
      TEMP=SIZE(I)
      SIZE(I)=SIZE(J)
      SIZE(J)=TEMP
      TEMP=STPT(I)
      STPT(I)=STPT(J)
      STPT(J)=TEMP
   20 CONTINUE
      IF(ITEST.EQ.1) GO TO 10
      END
