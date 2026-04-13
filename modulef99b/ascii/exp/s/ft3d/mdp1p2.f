      SUBROUTINE MDP1P2(D,P1,P2,IRES)
      REAL D(3),P1(2),P2(2)
      INTEGER IRES
C
C     RENVOIE D = DROITE MEDIATRICE DU SEGMENT PASSANT PAR LES POINTS
C      P1,P2
C
       REAL A(2),D1(3)
       CALL DPP(D1,P1,P2,IRES)
          IF(IRES)5,5,20
  5        A(1)=(P1(1)+P2(1))/2.
          A(2)=(P1(2)+P2(2))/2.
           IRES=0
          CALL DP1DR(D,A,D1)
      IF(D(2))10,10,30
10    D(1)=-D(1)
      D(2)=-D(2)
       D(3)=-D(3)
      IRES=-1
      GOTO 30
20    IRES=1
30    CONTINUE
      END
