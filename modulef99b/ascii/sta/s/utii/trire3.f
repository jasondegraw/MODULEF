      SUBROUTINE TRIRE3(CRITER,TABLAU,N)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRIER LE TABLEAU TABLAU(3,N) SELON CRITER(N)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  E SALTEL 1986
C  ...................................................................
      INTEGER CRITER(N),TABLAU(3,N),L,R,J,CRIT,TAB(3)
      IF ( N .EQ. 1 ) RETURN
      L = N / 2 + 1
      R = N
    2 IF ( L .LE. 1 ) GO TO 20
      L = L - 1
      CRIT = CRITER(L)
      TAB(1) = TABLAU(1,L)
      TAB(2) = TABLAU(2,L)
      TAB(3) = TABLAU(3,L)
      GO TO 3
   20 CRIT = CRITER(R)
      TAB(1) = TABLAU(1,R)
      TAB(2) = TABLAU(2,R)
      TAB(3) = TABLAU(3,R)
      CRITER(R) = CRITER(1)
      TABLAU(1,R) = TABLAU(1,1)
      TABLAU(2,R) = TABLAU(2,1)
      TABLAU(3,R) = TABLAU(3,1)
      R = R - 1
      IF ( R .EQ. 1 ) GO TO 10
    3 J = L
    4 I = J
      J = 2 * J
      IF ( J - R ) 5,6,8
    5 IF ( CRITER(J) .LT. CRITER(J+1) ) J = J + 1
    6 IF ( CRIT .GE. CRITER(J) ) GO TO 8
      CRITER(I) = CRITER(J)
      TABLAU(1,I) = TABLAU(1,J)
      TABLAU(2,I) = TABLAU(2,J)
      TABLAU(3,I) = TABLAU(3,J)
      GO TO 4
    8 CRITER(I) = CRIT
      TABLAU(1,I) = TAB(1)
      TABLAU(2,I) = TAB(2)
      TABLAU(3,I) = TAB(3)
      GO TO 2
   10 CRITER(1) = CRIT
      TABLAU(1,1) = TAB(1)
      TABLAU(2,1) = TAB(2)
      TABLAU(3,1) = TAB(3)
      END
