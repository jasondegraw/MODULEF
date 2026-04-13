      SUBROUTINE TRILEX(CRITER,TABLEA,N)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TRI LEXICOGRAPHIQUE SELON LES VALEURS DE CRITER(1,*)
C     ---    ET CRITER(2,*) CROISSANTES
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : E. SALTEL INRIA
C     ................................................................
      INTEGER N
      INTEGER CRITER(2,N),TABLEA(N)
      INTEGER L,R,J,I,TAB
      INTEGER CRIT1,CRIT2
C
      IF ( N .LE. 1 ) RETURN
      L = N/2 + 1
      R = N
2     IF ( L .LE. 1 )GO TO 20
      L = L - 1
      CRIT1 = CRITER(1,L)
      CRIT2 = CRITER(2,L)
      TAB  =  TABLEA(L)
      GO TO 3
20    CONTINUE
      CRIT1 = CRITER(1,R)
      CRIT2 = CRITER(2,R)
      TAB  =  TABLEA(R)
      CRITER(1,R) = CRITER(1,1)
      CRITER(2,R) = CRITER(2,1)
      TABLEA(R)  =  TABLEA(1)
      R = R - 1
      IF ( R .EQ. 1 ) GO TO 999
3     J = L
4     I = J
      J = 2*J
      IF ( J-R .LT. 0 ) THEN
        GO TO 5
      ELSE IF ( J .EQ. R ) THEN
        GO TO 6
      ELSE
        GO TO 8
      END IF
5     IF ( CRITER(1,J) .LT. CRITER(1,J+1) ) THEN
         J = J + 1
      ELSE IF (    CRITER(1,J) .EQ. CRITER(1,J+1)
     +       .AND. CRITER(2,J) .LT. CRITER(2,J+1) ) THEN
         J = J + 1
      END IF
6     IF ( CRIT1 .GT. CRITER(1,J) ) GO TO 8
      IF ( CRIT1.EQ.CRITER(1,J) .AND. CRIT2.GE.CRITER(2,J)) GO TO 8
      CRITER(1,I) = CRITER(1,J)
      CRITER(2,I) = CRITER(2,J)
      TABLEA(I)  =  TABLEA(J)
      GO TO 4
8     CRITER(1,I) = CRIT1
      CRITER(2,I) = CRIT2
      TABLEA(I)  =  TAB
      GO TO 2
999   CRITER(1,1) = CRIT1
      CRITER(2,1) = CRIT2
      TABLEA(1)  =  TAB
      END
