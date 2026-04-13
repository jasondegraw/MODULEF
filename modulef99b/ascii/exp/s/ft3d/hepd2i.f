      SUBROUTINE HEPD2I(CRITER,RECORD,N)
      INTEGER N,RECORD(2,N)   
      DOUBLE PRECISION CRITER(N)
C     TRIE SELON LES VALEURS DE CRITER CROISSANTES
C     RECORD SUIT LE REORDONNANCEMENT
C--------------------------------------------------------------------
      INTEGER L,R,J,I
      INTEGER REC(2)
      DOUBLE PRECISION CRIT
C
      IF(N.LE.1)THEN
        RETURN
      ENDIF
      L=N/2+1
      R=N
2     IF(L.LE.1)GOTO 20
      L=L-1
      REC(1)=RECORD(1,L)
      REC(2)=RECORD(2,L)
      CRIT=CRITER(L)
      GOTO 3
20    CONTINUE
      REC(1)=RECORD(1,R)
      REC(2)=RECORD(2,R)
      CRIT=CRITER(R)
      RECORD(1,R)=RECORD(1,1)
      RECORD(2,R)=RECORD(2,1)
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
      RECORD(1,I)=RECORD(1,J)
      RECORD(2,I)=RECORD(2,J)
      CRITER(I)=CRITER(J)
      GOTO 4
8     RECORD(1,I)=REC(1)
      RECORD(2,I)=REC(2)
      CRITER(I)=CRIT
      GOTO 2
999   RECORD(1,1)=REC(1)
      RECORD(2,1)=REC(2)
      CRITER(1)=CRIT
      END
