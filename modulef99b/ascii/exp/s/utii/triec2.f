      SUBROUTINE TRIEC2(CRITER,TABLEA,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRIER LE TABLEAU TABLEA(N) SELON CRITER(N)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  E SALTEL 1986
C  ...................................................................
      INTEGER TABLEA(N),L,R,J,TAB
      REAL  CRITER(N),CRIT
      IF ( N .EQ. 1 ) RETURN
      L = N / 2 + 1
      R = N
    2 IF ( L .LE. 1 ) GO TO 20
      L = L - 1
      CRIT = CRITER(L)
      TAB = TABLEA(L)
      GO TO 3
   20 CRIT = CRITER(R)
      TAB = TABLEA(R)
      CRITER(R) = CRITER(1)
      TABLEA(R) = TABLEA(1)
      R = R - 1
      IF ( R .EQ. 1 ) GO TO 10
    3 J = L
    4 I = J
      J = 2 * J
      IF ( J - R ) 5,6,8
    5 IF ( CRITER(J) .LT. CRITER(J+1) ) J = J + 1
    6 IF ( CRIT .GE. CRITER(J) ) GO TO 8
      CRITER(I) = CRITER(J)
      TABLEA(I) = TABLEA(J)
      GO TO 4
    8 CRITER(I) = CRIT
      TABLEA(I) = TAB
      GO TO 2
   10 CRITER(1) = CRIT
      TABLEA(1) = TAB
      END
