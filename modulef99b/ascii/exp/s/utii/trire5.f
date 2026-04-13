      SUBROUTINE TRIRE5(CRITER,TABLEA,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRIER LE TABLEAU TABLEA(2,N) SELON CRITER(N)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  E SALTEL 1986
C  ...................................................................
      INTEGER CRITER(N),TABLEA(2,N),L,R,J,CRIT,TAB(2)
      IF ( N .EQ. 1 ) RETURN
      L = N / 2 + 1
      R = N
    2 IF ( L .LE. 1 ) GO TO 20
      L = L - 1
      CRIT = CRITER(L)
      TAB(1) = TABLEA(1,L)
      TAB(2) = TABLEA(2,L)
      GO TO 3
   20 CRIT = CRITER(R)
      TAB(1) = TABLEA(1,R)
      TAB(2) = TABLEA(2,R)
      CRITER(R) = CRITER(1)
      TABLEA(1,R) = TABLEA(1,1)
      TABLEA(2,R) = TABLEA(2,1)
      R = R - 1
      IF ( R .EQ. 1 ) GO TO 10
    3 J = L
    4 I = J
      J = 2 * J
      IF ( J - R ) 5,6,8
    5 IF ( CRITER(J) .LT. CRITER(J+1) ) J = J + 1
    6 IF ( CRIT .GE. CRITER(J) ) GO TO 8
      CRITER(I) = CRITER(J)
      TABLEA(1,I) = TABLEA(1,J)
      TABLEA(2,I) = TABLEA(2,J)
      GO TO 4
    8 CRITER(I) = CRIT
      TABLEA(1,I) = TAB(1)
      TABLEA(2,I) = TAB(2)
      GO TO 2
   10 CRITER(1) = CRIT
      TABLEA(1,1) = TAB(1)
      TABLEA(2,1) = TAB(2)
      END
