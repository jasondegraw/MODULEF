      SUBROUTINE TRIRE1(CRITER,TABLAU,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRIER LE TABLEAU TABLAU(N) SELON CRITER(N)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  E SALTEL 1986
C  ...................................................................
      INTEGER TABLAU(N),L,R,J,TAB
      REAL CRITER(N),CRIT
      IF ( N .EQ. 1 ) RETURN
      L = N / 2 + 1
      R = N
    2 IF ( L .LE. 1 ) GO TO 20
      L = L - 1
      CRIT = CRITER(L)
      TAB = TABLAU(L)
      GO TO 3
   20 CRIT = CRITER(R)
      TAB = TABLAU(R)
      CRITER(R) = CRITER(1)
      TABLAU(R) = TABLAU(1)
      R = R - 1
      IF ( R .EQ. 1 ) GO TO 10
    3 J = L
    4 I = J
      J = 2 * J
      IF ( J - R ) 5,6,8
    5 IF ( CRITER(J) .LT. CRITER(J+1) ) J = J + 1
    6 IF ( CRIT .GE. CRITER(J) ) GO TO 8
      CRITER(I) = CRITER(J)
      TABLAU(I) = TABLAU(J)
      GO TO 4
    8 CRITER(I) = CRIT
      TABLAU(I) = TAB
      GO TO 2
   10 CRITER(1) = CRIT
      TABLAU(1) = TAB
      END
