      SUBROUTINE HEAPI(CRITER,N)  
      INTEGER N
      INTEGER CRITER(N)
C     TRIE SELON LES VALEURS DE CRITER CROISSANTES
C-------------------------------------------------------------
      INTEGER L,J,R,I
      INTEGER CRIT
C       
      IF(N.LE.1)THEN
        RETURN
      ENDIF
      L=N/2+1
      R=N
2     IF(L.LE.1)GOTO 20
      L=L-1
      CRIT=CRITER(L)
      GOTO 3
20    CONTINUE
      CRIT=CRITER(R)
      CRITER(R)=CRITER(1)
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
5     IF(CRITER(J).LT.CRITER(J+1))J=J+1
6     IF(CRIT.GE.CRITER(J))GOTO 8
      CRITER(I)=CRITER(J)
      GOTO 4
8     CONTINUE
      CRITER(I)=CRIT
      GOTO 2
999   CONTINUE
      CRITER(1)=CRIT
      END    
