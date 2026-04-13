      SUBROUTINE SCSO2D(P1,P2,MASQ,FREJET,FCLPP2)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : COUPE LE SEGMENT (P1,P2) PAR LE CADRE DEFINI PAR MASQ
C  ---
C     IN : MASQ EST LE CADRE (XG,XD,YB,YH)
C          P1  EXTREMITEE DU SEGMENT  X1,Y1
C          P2  EXTREMITEE DU SEGMENT  X2,Y2
C     OUT :   FCLPP2=TRUE  SI LE POINT P2 EST DECOUPE
C             FREJET=TRUE  SI REJET DE LA LIGNE
C                          SINON P1,P2 DONNE LE NOUVEAU SEGMENT
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     F . HECHT LE 27 AOUT 1985
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL P1(2),P2(2),MASQ(4),COPY,X
      INTEGER K,I,J
      LOGICAL FREJET,FCLPP2,SWAP
 
      FCLPP2 =      MASQ(1).LE.P2(1).AND.MASQ(2).GE.P2(1)
     &         .AND.MASQ(3).LE.P2(2).AND.MASQ(4).GE.P2(2)
 
      SWAP = .FALSE.
      FREJET =.TRUE.
      K = 1
      I = 1
      J = 2
10    CONTINUE
      IF(P1(I).GE.P2(I)) THEN
       SWAP  = .NOT.SWAP
       COPY  = P1(1)
       P1(1) = P2(1)
       P2(1) = COPY
       COPY  = P1(2)
       P1(2) = P2(2)
       P2(2) = COPY
      ENDIF
      X = MASQ(K)
      IF( P1(I).LT.X) THEN
        IF(P2(I).GE.X) THEN
          P1(J) = ((X-P1(I))*P2(J) + (P2(I)-X)*P1(J)) / (P2(I) - P1(I))
          P1(I) = X
        ELSE
          RETURN
        ENDIF
      ENDIF
      K = K + 1
      X = MASQ(K)
      IF( P2(I).GT.X) THEN
        IF(P1(I).LE.X) THEN
          P2(J) = ((X-P1(I))*P2(J) + (P2(I)-X)*P1(J)) / (P2(I) - P1(I))
          P2(I) = X
        ELSE
          RETURN
        ENDIF
      ENDIF
      IF(K.EQ.2) THEN
         K = 3
         I = 2
         J = 1
         GOTO 10
      ENDIF
      FREJET = .FALSE.
      IF(SWAP) THEN
       COPY  = P1(1)
       P1(1) = P2(1)
       P2(1) = COPY
       COPY  = P1(2)
       P1(2) = P2(2)
       P2(2) = COPY
      ENDIF
      END
