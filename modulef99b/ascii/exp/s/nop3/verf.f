      SUBROUTINE VERF(VOL,MT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP VERF
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     UN CONTROLE DE LA NON DEGENERESCENCE DES ELEMENTS
C     TEST SUR LE VOLUME
C ......................................................................
      DIMENSION VOL(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
 1275 FORMAT(//1X,10('*'),'ATTENTION',I8,'ELEMENTS ERRONES'//)
      ITEST=0
      DO 275 J=1,MT
      IF(VOL(J).GT.0.0) GOTO 275
      ITEST=ITEST+1
  275 CONTINUE
      IF(ITEST.EQ.0) RETURN
      WRITE (IMPRIM,1275) ITEST
      END
