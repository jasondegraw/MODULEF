      REAL FUNCTION DSPOSG(PN,P1,P2)
C ======================================================================
C BUT : RETOURNE LA DISTANCE DU POINT PN AU SEGMENT P1 P2
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA MAI 1988
C ======================================================================
C
C
      REAL PN(3),P1(3),P2(3),V1(3),V2(3),VD(3)
C
      SEG = DIST2P(P1,P2)
      DIST1 = DIST2P(PN,P1)
C      DIST2 = DIST2P(PN,P2)   OPTIM
C
      DO 1 I = 1 , 3
         VD(I) = P2(I) - P1(I)
         V1(I) = PN(I) - P1(I)
         V2(I) = P2(I) - PN(I)
    1 CONTINUE
C
      SCALA1 = PRDSCL(V1,VD)
      IF ( SCALA1 .LT. 1.E-4 ) THEN
         DSPOSG = SQRT(PRDSCL(V1,V1))
         RETURN
      ENDIF
C
      SCALA2 = PRDSCL(V2,VD)
      IF ( SCALA2 .LT. 1.E-4 ) THEN
         DSPOSG = SQRT(PRDSCL(V2,V2))
         RETURN
      ENDIF
C
      COSINU = SCALA1 / ( SEG * DIST1 )
      SINUS = SQRT( 1 - COSINU**2 )
C
      DSPOSG = DIST1 * SINUS
C
      END
