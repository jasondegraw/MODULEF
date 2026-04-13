      SUBROUTINE HEAP3I(CRITER,N)
      INTEGER N
      INTEGER CRITER(3,N)
C     TRIE SELON LES VALEURS DE CRITER(1,*) CROISSANTES
C     CRITER(2,*) ET CRITER(3,*) SUIVENT LE REORDONNANCEMENT
C-----------------------------------------------------------------
      INTEGER L,R,J,I
      INTEGER CRIT(3)
C
      IF(N.LE.1)THEN
        RETURN
      ENDIF
      L=N/2+1
      R=N
2     IF(L.LE.1)GOTO 20
      L=L-1
      CRIT(1)=CRITER(1,L)
      CRIT(2)=CRITER(2,L)
      CRIT(3)=CRITER(3,L)
      GOTO 3
20    CONTINUE
      CRIT(1)=CRITER(1,R)
      CRIT(2)=CRITER(2,R)
      CRIT(3)=CRITER(3,R)
      CRITER(1,R)=CRITER(1,1)
      CRITER(2,R)=CRITER(2,1)
      CRITER(3,R)=CRITER(3,1)
      R=R-1
      IF(R.EQ.1)GOTO 999
3     J=L
4     I=J
      J=2*J
      IF(J-R.LT.0)THEN
        GOTO 5
      ELSEIF(J.EQ.R)THEN
        GOTO 6
      ELSE
        GOTO 8
      ENDIF
5     IF(CRITER(1,J).LT.CRITER(1,J+1))J=J+1
6     IF(CRIT(1).GE.CRITER(1,J))GOTO 8
      CRITER(1,I)=CRITER(1,J)
      CRITER(2,I)=CRITER(2,J)
      CRITER(3,I)=CRITER(3,J)
      GOTO 4
8     CONTINUE
      CRITER(1,I)=CRIT(1)
      CRITER(2,I)=CRIT(2)
      CRITER(3,I)=CRIT(3)
      GOTO 2
999   CONTINUE
      CRITER(1,1)=CRIT(1)
      CRITER(2,1)=CRIT(2)
      CRITER(3,1)=CRIT(3)
      END
