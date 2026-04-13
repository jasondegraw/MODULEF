      SUBROUTINE TRIRE2(CRITER,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRIER LE TABLEAU CRITER(N,2)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  E SALTEL 1986
C  ...................................................................
      INTEGER CRITER(2,N),L,R,J,CRIT(2)
      IF ( N .EQ. 1 ) RETURN
      L = N / 2 + 1
      R = N
    2 IF ( L .LE. 1 ) GO TO 20
      L = L - 1
      CRIT(1) = CRITER(1,L)
      CRIT(2) = CRITER(2,L)
      GO TO 3
   20 CRIT(1) = CRITER(1,R)
      CRIT(2) = CRITER(2,R)
      CRITER(1,R) = CRITER(1,1)
      CRITER(2,R) = CRITER(2,1)
      R = R - 1
      IF ( R .EQ. 1 ) GO TO 10
    3 J = L
    4 I = J
      J = 2 * J
      IF ( J - R ) 5,6,8
    5 IF ( CRITER(1,J) .LT. CRITER(1,J+1) ) J = J + 1
    6 IF ( CRIT(1) .GE. CRITER(1,J) ) GO TO 8
      CRITER(1,I) = CRITER(1,J)
      CRITER(2,I) = CRITER(2,J)
      GO TO 4
    8 CRITER(1,I) = CRIT(1)
      CRITER(2,I) = CRIT(2)
      GO TO 2
   10 CRITER(1,1) = CRIT(1)
      CRITER(2,1) = CRIT(2)
      END
