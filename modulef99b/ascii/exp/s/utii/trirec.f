      SUBROUTINE TRIREC(CRITER,TABLAU,N,LONG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRIER LE TABLEAU TABLAU(4,N) SELON CRITER(N,1)ET ADAPTER LE
C  ---      TABLEAU CRITER(N,2)
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE  E SALTEL 1986
C  ...................................................................
      INTEGER CRITER(LONG,2),TABLAU(4,N),L,R,J,CRIT,TAB(3)
      IF ( N .EQ. 1 ) RETURN
      L = N / 2 + 1
      R = N
    2 IF ( L .LE. 1 ) GO TO 20
      L = L - 1
      CRIT = CRITER(L,1)
      CRIT1= CRITER(L,2)
      TAB(1) = TABLAU(1,L)
      TAB(2) = TABLAU(2,L)
      TAB(3) = TABLAU(3,L)
      GO TO 3
   20 CRIT = CRITER(R,1)
      CRIT1= CRITER(R,2)
      TAB(1) = TABLAU(1,R)
      TAB(2) = TABLAU(2,R)
      TAB(3) = TABLAU(3,R)
      CRITER(R,1) = CRITER(1,1)
      CRITER(R,2) = CRITER(1,2)
      TABLAU(1,R) = TABLAU(1,1)
      TABLAU(2,R) = TABLAU(2,1)
      TABLAU(3,R) = TABLAU(3,1)
      R = R - 1
      IF ( R .EQ. 1 ) GO TO 10
    3 J = L
    4 I = J
      J = 2 * J
      IF ( J - R ) 5,6,8
    5 IF ( CRITER(J,1) .LT. CRITER(J+1,1) ) J = J + 1
    6 IF ( CRIT .GE. CRITER(J,1) ) GO TO 8
      CRITER(I,1) = CRITER(J,1)
      CRITER(I,2) = CRITER(J,2)
      TABLAU(1,I) = TABLAU(1,J)
      TABLAU(2,I) = TABLAU(2,J)
      TABLAU(3,I) = TABLAU(3,J)
      GO TO 4
    8 CRITER(I,1) = CRIT
      CRITER(I,2) = CRIT1
      TABLAU(1,I) = TAB(1)
      TABLAU(2,I) = TAB(2)
      TABLAU(3,I) = TAB(3)
      GO TO 2
   10 CRITER(1,1) = CRIT
      CRITER(I,2) = CRIT1
      TABLAU(1,1) = TAB(1)
      TABLAU(2,1) = TAB(2)
      TABLAU(3,1) = TAB(3)
      END
