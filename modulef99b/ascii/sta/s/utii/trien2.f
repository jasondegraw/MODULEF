      SUBROUTINE TRIEN2(CRITER,TABLE,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRIER LE TABLE TABLE(N) SELON CRITER(N)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  E SALTEL 1986
C  ...................................................................
      INTEGER CRITER(N),TABLE(N),L,R,J,CRIT,TAB
      IF ( N .EQ. 1 ) RETURN
      L = N / 2 + 1
      R = N
    2 IF ( L .LE. 1 ) GO TO 20
      L = L - 1
      CRIT = CRITER(L)
      TAB = TABLE(L)
      GO TO 3
   20 CRIT = CRITER(R)
      TAB = TABLE(R)
      CRITER(R) = CRITER(1)
      TABLE(R) = TABLE(1)
      R = R - 1
      IF ( R .EQ. 1 ) GO TO 10
    3 J = L
    4 I = J
      J = 2 * J
      IF ( J - R ) 5,6,8
    5 IF ( CRITER(J) .LT. CRITER(J+1) ) J = J + 1
    6 IF ( CRIT .GE. CRITER(J) ) GO TO 8
      CRITER(I) = CRITER(J)
      TABLE(I) = TABLE(J)
      GO TO 4
    8 CRITER(I) = CRIT
      TABLE(I) = TAB
      GO TO 2
   10 CRITER(1) = CRIT
      TABLE(1) = TAB
      END
