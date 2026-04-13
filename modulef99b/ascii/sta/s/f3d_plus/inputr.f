      SUBROUTINE INPUTR(X)
C      LIRE UN REEL*4
      CHARACTER*32 BUF
      PRINT*,'?'
2     CONTINUE
      READ (*,'(A32)') BUF
      DO 3 I=32,1,-1
       IF(BUF(I:I).NE.' ') GOTO 4
3     CONTINUE
       X=0.
      RETURN
4     CONTINUE
      DO 5 J=1,I
       IF(BUF(J:J).NE.' ') GOTO 6
5     CONTINUE
6     CONTINUE
      DO 7 K=J,I
       IF(BUF(K:K).EQ.' ') GOTO 8
       IF(BUF(K:K).EQ.',') GOTO 8
       IF(BUF(K:K).EQ.';') GOTO 8
7     CONTINUE
      K=I+1
8     CONTINUE
      BUF(K:K)=' '
      K=K-1
      L=33
      DO 9 I=K,J,-1
       L=L-1
       BUF(L:L)=BUF(I:I)
9     CONTINUE
      IF(L.GT.1) BUF(1:L-1)=' '
      READ (BUF,'(E32.0)',ERR=10) X
      RETURN
10    PRINT *,'ERREUR DE LECTURE '
      GOTO 2
      END
