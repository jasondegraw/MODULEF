      SUBROUTINE ARC3P(P1,P2,P3,RES)
      REAL P1(2),P2(2),P3(2),RES(5)
C--------------------------------------------------------------
C      CALCUL UN ARC DE CERCLE PASSANT PAR 3 POINTS 
C            P1,P2,P3 ET EN LES JOIGNANTS DANS CET ORDRE
C      OUT: RES(1:5) DEFINI L'ARC
C           RES(1),RES(2) PREMIER POINT DE L'ARC
C           RES(3),RES(4) CENTRE DE L'ARC
C           RES(5) ANGLE DE L'ARC
C--------------------------------------------------------------
      REAL DIST,D1(3),D2(3),ANG1,ANG2,ANG3
      INTEGER IRES
      REAL PI
      DOUBLE PRECISION DX,DY
C
      PI=3.141592653
C        
C       PREMIER POINT DE L'ARC
      RES(3)=P1(1)
      RES(4)=P1(2)
      RES(5)=0.
      IF(ABS(P2(1)-P3(1)).LE.0.01)THEN
        IF(ABS(P2(2)-P3(2)).LE.0.01)THEN
C         ARC COMPLET DEFINI PAR 2 POINTS DIAMETRALEMENT OPPOSES
          RES(1)=(P1(1)+P2(1))/2.
          RES(2)=(P1(2)+P2(2))/2.
          RES(5)=3.1415926
          RETURN
        ENDIF
      ENDIF
      IF(ABS(P1(1)-P2(1)).LE.0.01)THEN
        IF(ABS(P1(2)-P2(2)).LE.0.01)THEN
C         DEMI ARC DE CERCLE PASSANT PAR 2 POINTS DIAMETRALEMENT OPPOSES
          RES(1)=(P1(1)+P3(1))/2.
          RES(2)=(P1(2)+P3(2))/2.
          RES(5)=3.1415926
          RETURN
        ENDIF
      ENDIF
C     ARC DE CERCLE PASSANT PAR 3 POINTS
C     DONT LE PREMIER ET LE DERNIER SONT LES EXTREMITES
      CALL MDP1P2(D1,P1(1),P2(1),IRES)
      CALL MDP1P2(D2,P2(1),P3(1),IRES)
C       CENTRE DE L'ARC
      CALL ITDD(RES(1),D1,D2,IRES)
      IF(IRES.EQ.0)THEN
           DY=P1(2)-RES(2)
           DX=P1(1)-RES(1)
           ANG1=ATAN2(DY,DX)
           DY=P2(2)-RES(2)
           DX=P2(1)-RES(1)
           ANG2=ATAN2(DY,DX) - ANG1
           DY=P3(2)-RES(2)
           DX=P3(1)-RES(1)
           ANG3=ATAN2(DY,DX) - ANG1
           ANG2 = MOD(ANG2+4.*PI,2.*PI)
           ANG3 = MOD(ANG3+4.*PI,2.*PI)
           IF(ANG2.LT.0.)THEN
             ANG2=2.*PI+ANG2
           ENDIF
           IF(ANG3.LT.0.)THEN
             ANG3=2.*PI+ANG3
           ENDIF
         RES(5)=ANG3
         IF(ANG2.GT.ANG3)THEN
           RES(5)=RES(5)-2.*PI
         ENDIF
      ENDIF
      END
