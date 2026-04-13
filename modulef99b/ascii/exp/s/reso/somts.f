      SUBROUTINE SOMTS(NORD,B4V,B4N,MUA4,RMUA5,LIND,IERR,
     +INDEX,TOL,ICONT)
C **********************************************************************
C
C     ESEGUE IL TEST ( A X - B ) .GE. 0
C
C **********************************************************************
      DIMENSION B4V(*),B4N(*),MUA4(*),RMUA5(*),LIND(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(3X,'ERRORE INDICI UGUALI',I4,2E16.8)
      ICONT=0
      IERR=0
      DO 10 K=1,NORD
      NUMERO=MUA4(K+1)-MUA4(K)
      SUM=0.
      IND=K-NUMERO+1
      DO 1 J=IND,K
      JJ=MUA4(K)+J-IND+1
    1 SUM=SUM+RMUA5(JJ)*B4N(J)
      IF(K.EQ.NORD) GOTO 2
      KP=K+1
      DO 3 J=KP,NORD
      IDIF=J-(MUA4(J+1)-MUA4(J))+1
      IF(K.LT.IDIF) GOTO 3
      IZ=MUA4(J)+K-IDIF+1
      SUM=SUM+RMUA5(IZ)*B4N(J)
    3 CONTINUE
    2 DIF=SUM-B4V(K)
      IF(DIF+TOL*ABS(SUM))13,10,10
   13 IF(INDEX.EQ.0) GO TO 11
      DO 12 I=1,INDEX
      IF(K.NE.LIND(I)) GOTO 12
      WRITE (IMPRIM,100) K,SUM,B4V(K)
      IERR=1
      RETURN
   12 CONTINUE
   11 LIND(INDEX+1) = K
      INDEX=INDEX+1
      ICONT=1
   10 CONTINUE
      END
