      SUBROUTINE QPSUB (N, M, MEQ, G, C, CN, IPRINT, INFO)
C ......................................................................
C                    QBSUP
C SOUS PROGRAMME APPELE PAR VMCON
C DE POWELL
C UTILISE POUR LES PROJECTION EN TRIDIM
C ......................................................................
C
      DIMENSION G(*),B(4,4),C(*),CN(4,*),DELTA(70),VLAM(10)
      DIMENSION GM(4),CM(10),BDL(4),BDU(4),H(8,8),LT(26)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
            COMMON/VMCONC/W(104)
            EQUIVALENCE (W(1),VLAM(1)),(W(11),DELTA(1)),(W(85),B(1,1))
  150 FORMAT (/5X, 'THE GIVEN CONSTRAINTS SEEM TO BE INCONSISTENT')
  170 FORMAT (/5X, 'VE02AD FINDS THAT AN ARTIFICIAL BOUND IS ACTIVE',
     + /5X, 'THE PREDICTED CHANGE IN THE VARIABLES EXCEEDS VLARGE',
     + /5X, 'IT MAY BE NECESSARY TO REDUCE THE SIZE OF THE VARIABLES')
      VLARGE = 1.0E6
      VSMALL = 1.0E-6
      FEASP = 0.9D0
      NP = N + 1
      NPP = NP + NP
      MTOTAL = M + NPP
      NSIX = 6 * NP
      INFO = 1
      MACT = MEQ + 1
      MODE = 1
       IB=4
       IH=8
      DO 10 I=1,N
         BDL(I) = -VLARGE
         BDU(I) = VLARGE
   10 DELTA(I) = 0.0E0
      BDL(NP) = 0.0E0
      DELTA(NP) = 1.0E0
      IF (MEQ .LE. 0) GO TO 30
      DO 20 K=1,MEQ
   20 LT(K) = K + NPP
   30 LT(MACT) = NPP
      GM(NP) = VLARGE
      DO 40 I=1,NP
         B(I,NP) = 0.0E0
   40 B(NP,I) = 0.0E0
   50 DO 60 I=1,N
   60 GM(I) = -G(I)
      DO 80 K=1,M
         IF (K .LE. MEQ) GO TO 70
         IF (C(K) .LT. 0.0E0) GO TO 70
         CM(K) = -C(K)
         CN(NP,K) = 0.0E0
         GO TO 80
   70    CM(K) = 0.0E0
         CN(NP,K) = C(K)
   80 VLAM(K) = 0.0E0
      BDU(NP) = 1.0E0
      IFLAG = -1
   90 CALL VE02A(NP,MTOTAL,B,IB,GM,CN,IB,CM,BDL,BDU,DELTA,
     + MACT,MEQ,H,IH,LT,MODE)
      IF (DELTA(NP) .LE. VSMALL) GO TO 140
      DO 100 J=1,MACT
         IF (LT(J) .GT. NPP) GO TO 100
         IF (LT(J) .LT. NPP) GO TO 160
         IFLAG = 1
  100 CONTINUE
      IF (IFLAG .GE. 1) GO TO 110
      IF (IFLAG .GE. 0) GO TO 140
      BDU(NP) = FEASP * DELTA(NP)
      IFLAG = 0
      GO TO 90
  110 DO 130 J=1,MACT
         K = LT(J) - NPP
         IF (K .LE. 0) GO TO 130
         DO 120 I=1,N
  120    VLAM(K) = VLAM(K) + H(NP+J,I) * DELTA(NSIX+I)
  130 CONTINUE
      GO TO 180
  140 INFO = 5
      IF (IPRINT .LT. 0) GO TO 180
      WRITE (IMPRIM,150)
      GO TO 180
  160 INFO = 6
      IF (IPRINT .LT. 0) GO TO 180
      WRITE (IMPRIM,170)
  180 RETURN
      END
