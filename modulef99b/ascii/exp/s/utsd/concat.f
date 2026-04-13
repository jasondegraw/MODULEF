      SUBROUTINE CONCAT(U1,L1,U2,L2,IOPT,US,LS,N1)
C  SUBROUTINE CONCAT
C
      DIMENSION U1(*),U2(*),US(*)
C
      IF (IOPT .EQ. 0) RETURN
      LS = 0
      N1 = 0
      GO TO (1,5),IOPT
C   U1 ET U2 SONT DANS L ORDRE CROISSANT
    1 CONTINUE
      DO 2 J=1,L1
      IF ( U1(J) .GT. U2(1) ) GO TO 3
      LS = LS + 1
      N1 = N1 + 1
      US(LS) = U1(J)
    2 CONTINUE
    3 CONTINUE
      DO 4 J=1,L2
      LS = LS + 1
      US(LS) = U2(J)
    4 CONTINUE
      RETURN
    5 CONTINUE
C   U1 ET U2 SONT DANS L ORDRE DECROISSANT
      DO 6 J=1,L1
      IF ( U1(J) .LT. U2(1) ) GO TO 7
      LS = LS + 1
      N1 = N1 + 1
      US(LS) = U1(J)
    6 CONTINUE
    7 CONTINUE
      DO 8 J=1,L2
      LS = LS + 1
      US(LS) = U2(J)
    8 CONTINUE
      END
