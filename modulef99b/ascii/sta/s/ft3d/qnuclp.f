      SUBROUTINE QNUCLP(IPLAN,EPS,PT,P1,P2)
      REAL EPS,PT(4),P1(4),P2(4)
C     CALCUL L'INTERSECTION DU SEGMENT P1,P2  AVEC UN PLAN LIMITANT
C     CE CLIPPING : LE POINT D'INTERSECTION EST RENVOYE DANS PT
C     IPLAN=1
C           EPS=1.   PLAN    X=Z
C           EPS=-1.  PLAN    X=-Z
C     IPLAN =2
C           EPS=1.   PLAN    Y=Z
C           EPS=-1.  PLAN    Y=-Z
C     IPLAN=3
C           PLAN Z=EPS
C
      REAL  LAMBDA,PP(3),AA
      INTEGER IPLAN,I

      GOTO (1,2,3),IPLAN
1     CONTINUE
C     PLAN   X=EPS*Z
      AA=EPS*(P2(3)-P1(3))-P2(1)+P1(1)
      IF(AA.NE.0.)THEN
        LAMBDA = (P1(1)-EPS*P1(3))/AA
      ELSE 
        LAMBDA=1.
      ENDIF
      PP(3)=P1(3)+LAMBDA*(P2(3)-P1(3))
      PP(2)=P1(2)+LAMBDA*(P2(2)-P1(2))
      PP(1)=EPS*PP(3)
      GOTO  10
2     CONTINUE
C     PLAN  Y=EPS*Z
      AA=EPS*(P2(3)-P1(3))-P2(2)+P1(2)
      IF(AA.NE.0.)THEN
        LAMBDA=  (P1(2)-EPS*P1(3))/AA
      ELSE 
        LAMBDA=1.
      ENDIF
      PP(3)=P1(3)+LAMBDA*(P2(3)-P1(3))
      PP(2)=EPS*PP(3)
      PP(1)=P1(1)+LAMBDA*(P2(1)-P1(1))
      GOTO 10
3     CONTINUE
C     PLAN  Z =EPS
      AA=P2(3)-P1(3)
      IF(AA.NE.0.)THEN
        LAMBDA = (EPS-P1(3))/AA
      ELSE 
        LAMBDA=1.
      ENDIF
      PP(1)=P1(1)+LAMBDA*(P2(1)-P1(1))
      PP(2)=P1(2)+LAMBDA*(P2(2)-P1(2))
      PP(3)=EPS
C
10    CONTINUE
      DO 100 I=1,3
100   PT (I)=PP(I)
      RETURN
      END
