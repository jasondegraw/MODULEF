      SUBROUTINE HEAX2R(CRITER,RECORD,N)
      INTEGER N
      REAL CRITER(2,N)
      INTEGER RECORD(N)
C     TRIE LEXICOGRAPHIQUE SELON LES VALEURS DE CRITER(1,*) 
C     ET CRITER(2,*) CROISSANTES
C------------------------------------------------------------------
      INTEGER L,R,J,I,REC
      REAL CRIT1,CRIT2
C
      IF(N.LE.1)THEN
        RETURN
      ENDIF
      L=N/2+1
      R=N
2     IF(L.LE.1)GOTO 20
      L=L-1
      REC=RECORD(L)
      CRIT1=CRITER(1,L)
      CRIT2=CRITER(2,L)
      GOTO 3
20    CONTINUE
      REC=RECORD(R)
      CRIT1=CRITER(1,R)
      CRIT2=CRITER(2,R)
      RECORD(R)=RECORD(1)
      CRITER(1,R)=CRITER(1,1)
      CRITER(2,R)=CRITER(2,1)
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
5     IF(CRITER(1,J).LT.CRITER(1,J+1))THEN
         J=J+1
      ELSEIF (     CRITER(1,J).EQ.CRITER(1,J+1)
     +        .AND.CRITER(2,J).LT.CRITER(2,J+1)) THEN
         J=J+1
      ENDIF
6     IF(CRIT1.GT.CRITER(1,J))GOTO 8
      IF(CRIT1.EQ.CRITER(1,J).AND.CRIT2.GE.CRITER(2,J)) GOTO 8
      RECORD(I)=RECORD(J)
      CRITER(1,I)=CRITER(1,J)
      CRITER(2,I)=CRITER(2,J)
      GOTO 4
8     CRITER(1,I)=CRIT1
      CRITER(2,I)=CRIT2
      RECORD(I)=REC
      GOTO 2
999   CRITER(1,1)=CRIT1
      CRITER(2,1)=CRIT2
      RECORD(1)=REC
      END
