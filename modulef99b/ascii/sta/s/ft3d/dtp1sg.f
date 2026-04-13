      REAL FUNCTION DTP1SG(P,P1,P2)
      REAL P1(2),P2(2),P(2)
C
C     DTP1SG= DISTANCE DU POINT P AU SEGMENT DEFINI PAR
C     LES 2 POINTS P1 ET P2
C
      REAL A,B,C,PJ(2),SCALA
C
C     DROITE P1P2 PASSANT PAR P1 ET P2
      A=P1(2)-P2(2)
      B=P2(1)-P1(1)
      SCALA=SQRT(A**2+B**2)
      IF(SCALA.NE.0.)THEN
        A=A/SCALA
        B=B/SCALA
        C=-(A*P1(1)+B*P1(2))
      ELSE
        DTP1SG=SQRT((P(1)-P1(1))**2+(P(2)-P1(2))**2)
        RETURN
      ENDIF
 
C     DISTANCE DE P A P1P2
      DTP1SG=ABS(A*P(1)+B*P(2)+C)
 
C     PJ= PROJECTION SUR P1P2 DE P
      PJ(1)=P(1)*B**2-A*C-A*B*P(2)
      PJ(2)=P(2)*A**2-C*B-A*B*P(1)
 
C     PJ EST-IL ENTRE P1 ET P2
      SCALA= (P1(1)-PJ(1))*(P2(1)-PJ(1))+(P1(2)-PJ(2))*(P2(2)-PJ(2))
      IF(SCALA.GE.1.E-5)THEN
C       PJ A L'EXTERIEUR DE P1 P2
        DTP1SG=SQRT(MIN((P(1)-P1(1))**2+(P(2)-P1(2))**2,
     +             (P(1)-P2(1))**2+(P(2)-P2(2))**2 ))
      ENDIF
      END
