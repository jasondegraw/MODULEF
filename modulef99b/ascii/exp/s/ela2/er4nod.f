      SUBROUTINE ER4NOD(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  SURFAC,LSURFA,AE)
C **********************************************************************
C
C     BUT:  CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR D'UN
C     ~~~   ELEMENT LIAISON LINK4NOD
C
C     PARAMETRES D'ENTREE :
C     ~~~~~~~~~~~~~~~~~~~
C     SURFAC(1) : MODULE DE REACTION AU CISAILLEMENT(KH)
C     SURFAC(2) : MODULE DE REACTION A LA DILATANCE(KV)
C     SURFAC(3) : EPAISSEUR DE LA ZONE DE CONTACT
C ======================================================================
C     PROGRAMMEUR:  N.TAKORABET  CEBTP/SES  ST-REMY (PARIS) MAI/1986
C ======================================================================
      REAL X(*),Y(*)
      DOUBLE PRECISION AE(*),SURFAC(*),KH,KV,A,B,AL,XX,YY,
     +                 C,S,C2,S2,CS,EPS
      COMMON/THELA0/I,INDICS,K,L,KH,KV,A,B,XX,YY,AL,EPS,C,S,
     +               C2,S2,CS,NWW(994)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC = 1
      NMMAST= 36*NBREMO
C
      IF (NOCAL.EQ.2) GO TO 10
      NINDI = 1
      LSURFA= 3*NBREMO
      RETURN
   10 CONTINUE
      CALL AZEROD(1,1,36,AE)
C
      IF(INDICS.NE.1) THEN
C
          XX = DBLE(X(3))-DBLE(X(1))
          YY = DBLE(Y(3))-DBLE(Y(1))
          AL = DSQRT(XX*XX+YY*YY)
          C  = XX/AL
          S  = YY/AL
          EPS= 1.D-03
          IF (DABS(C).LT.EPS) C = 0.D00
          IF (DABS(S).LT.EPS) S = 0.D00
          C2 = C*C
          S2 = S*S
          CS = C*S
          KH = SURFAC(1)
          KV = SURFAC(2)
          A  = SURFAC(3)
          B  = (A*AL)/6.D0
C
          INDICS = 1
      ENDIF
C
C     CALCUL DE LA RAIDEUR ELEMENTAIRE
C     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      AE(1) = B*(2.D00*(C2*KH + S2*KV))
      AE(2) = B*(2.D00*(CS*KH - CS*KV))
      AE(3) = B*(2.D00*(S2*KH + C2*KV))
      AE(4) = B*(C2*KH + S2*KV)
      AE(5) = B*(CS*KH - CS*KV)
      AE(6) = B*(2.D00*(C2*KH + S2*KV))
      AE(7) = B*(CS*KH - CS*KV)
      AE(8) = B*(S2*KH + C2*KV)
      AE(9) = B*(2.D00*(CS*KH - CS*KV))
      AE(10)= B*(2.D00*(S2*KH + C2*KV))
      AE(11)=-B*(C2*KH + S2*KV)
      AE(12)=-AE(7)
      AE(13)=-AE(6)
      AE(14)=-AE(9)
      AE(15)= AE(1)
      AE(16)=-AE(7)
      AE(17)=-AE(8)
      AE(18)= AE(14)
      AE(19)=-AE(10)
      AE(20)=-AE(18)
      AE(21)= AE(10)
      AE(22)=-AE(1)
      AE(23)= AE(14)
      AE(24)= AE(11)
      AE(25)=-AE(7)
      AE(26)= AE(4)
      AE(27)= AE(7)
      AE(28)= AE(1)
      AE(29)=-AE(9)
      AE(30)=-AE(3)
      AE(31)=-AE(7)
      AE(32)=-AE(8)
      AE(33)= AE(7)
      AE(34)= AE(8)
      AE(35)=-AE(9)
      AE(36)= AE(3)
C
      END
