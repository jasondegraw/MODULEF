      SUBROUTINE CALNW1 (BUNEWT,BUJT,DUDX,DUDY)
C ********************************************************************
C
C BUT DU S.P. :
C -------------
C CALCULER LE TERME NON-LINEAIRE (NEWTON) DECENTRE
C
C PARAMETRES D'ENTREE :
C ---------------------
C DUDX(2),DUDY(2)  : DERIVEES PARTIELLES DU VECTEUR VITESSE DANS
C                    LE TRIANGLE COURANT * AIRE
C BUJT(6,6)        : TERME CONVECTIF (POINT FIXE)
C
C PARAMETRES DE SORTIE :
C ----------------------
C BUNEWT(6,6)      : TERME CONVECTIF (NEWTON)
C
C *******************************************************************
C PROGRAMMEUR : R. TOUZANI    E.P.F.L.         MARS  1985.
C *******************************************************************
C
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      REAL X,Y
C
      COMMON /COMMAT/ SCANN,SQANN,SCATN,SQATN,AIRE,USA,USCOT2,
     +                ANX,ANY,ATX,ATY,EPS,X,Y
      COMMON /UPWIND/ SCATGN(3,3),VT1(2,3),VT2(2,3),XL(3),AL(2,3)
C
      DIMENSION EPS(3),IP(3),X(3),Y(3),BUJT(6,*),BUNEWT(6,*)
      DIMENSION SCANN(3,3),SQANN(3,3),SCATN(3,3),SQATN(3,3)
      DIMENSION USCOT2(3),ATX(3),ATY(3),ANX(3),ANY(3),BL(2,3)
      DIMENSION DUDX(*),DUDY(*),D1(3,2),D2(3,2),E1(3,2),E2(3,2)
      PARAMETER (UN=1.D0,TROIS=3.D0)
      DATA IP /2,3,1/
C
      DO 10 K=1,3
        KP = IP(K)
        KPP = IP(KP)
        ZZ = TROIS*EPS(KP)/XL(K)/SCATN(KP,KPP)
        D1(K,1) = -ATX(KPP)*SCATN(K,KP )*ZZ
        D1(K,2) = -ATY(KPP)*SCATN(K,KP )*ZZ
        D2(K,1) = -ATX(KP )*SCATN(K,KPP)*ZZ
        D2(K,2) = -ATY(KP )*SCATN(K,KPP)*ZZ
        E1(K,1) = -ATX(KPP)*SCANN(K,KP )*ZZ
        E1(K,2) = -ATY(KPP)*SCANN(K,KP )*ZZ
        E2(K,1) = -ATX(KP )*SCANN(K,KPP)*ZZ
        E2(K,2) = -ATY(KP )*SCANN(K,KPP)*ZZ
        BL(1,K) = UN - AL(1,K)
        BL(2,K) = UN - AL(2,K)
   10 CONTINUE
C
      DO 20 K=1,3
        KP = IP(K)
        KPP = IP(KP)
        ZTX = EPS(K)*ATX(K)/XL(K)
        ZTY = EPS(K)*ATY(K)/XL(K)
        ZX = ANX(K)/XL(K)
        ZY = ANY(K)/XL(K)
        ZZX = ANX(KPP)/XL(KPP)
        ZZY = ANY(KPP)/XL(KPP)
C
        B1 = BL(1,KPP)*E1(KPP,1)-BL(2,KPP)*E2(KPP,1)+AL(2,K)*E2(K,1)
        B2 = BL(1,KPP)*E1(KPP,2)-BL(2,KPP)*E2(KPP,2)+AL(2,K)*E2(K,2)
        C1 = AL(1,KPP)*E1(KPP,1) - BL(1,K)*E1(K,1) + BL(2,K)*E2(K,1)
        C2 = AL(1,KPP)*E1(KPP,2) - BL(1,K)*E1(K,2) + BL(2,K)*E2(K,2)
        BUNEWT(K,K) = BUJT(K,K) + ZZX*(DUDX(1)*B1 + DUDY(1)*B2) -
     +                ZX*(DUDX(1)*C1 + DUDY(1)*C2) +
     +               ZZY*(DUDX(2)*B1 + DUDY(2)*B2) -
     +                ZY*(DUDX(2)*C1 + DUDY(2)*C2)
C
        B1 = AL(1,KP)*E1(KP,1) + AL(2,K)*E2(K,1)
        B2 = AL(1,KP)*E1(KP,2) + AL(2,K)*E2(K,2)
        C1 = BL(1,K)*E1(K,1) - BL(2,K)*E2(K,1) + AL(2,KP)*E2(KP,1)
        C2 = BL(1,K)*E1(K,2) - BL(2,K)*E2(K,2) + AL(2,KP)*E2(KP,2)
        BUNEWT(KP,K) = BUJT(KP,K) - ZZX*(DUDX(1)*B1 + DUDY(1)*B2) -
     +                 ZX*(DUDX(1)*C1 + DUDY(1)*C2) -
     +                ZZY*(DUDX(2)*B1 + DUDY(2)*B2) -
     +                 ZY*(DUDX(2)*C1 + DUDY(2)*C2)
C
        B1 = AL(1,KP)*E1(KP,1)-BL(1,KPP)*E1(KPP,1)+BL(2,KPP)*E2(KPP,1)
        B2 = AL(1,KP)*E1(KP,2)-BL(1,KPP)*E1(KPP,2)+BL(2,KPP)*E2(KPP,2)
        C1 = AL(1,KPP)*E1(KPP,1) + AL(2,KP)*E2(KP,1)
        C2 = AL(1,KPP)*E1(KPP,2) + AL(2,KP)*E2(KP,2)
        BUNEWT(KPP,K) = BUJT(KPP,K) + ZZX*(DUDX(1)*B1 + DUDY(1)*B2) +
     +                  ZX*(DUDX(1)*C1 + DUDY(1)*C2) +
     +                 ZZY*(DUDX(2)*B1 + DUDY(2)*B2) +
     +                  ZY*(DUDX(2)*C1 + DUDY(2)*C2)
C
C
        B1 = BL(2,K)*D2(K,1) - BL(1,K)*D1(K,1)
        B2 = BL(2,K)*D2(K,2) - BL(1,K)*D1(K,2)
        BUNEWT(K+3,K) = BUJT(K+3,K) + ZX*(DUDX(1)*B1 + DUDY(1)*B2)
     +                - ZZX*AL(2,K)*(DUDX(1)*D2(K,1) + DUDY(1)
     +                *D2(K,2)) +  ZY*(DUDX(2)*B1 + DUDY(2)*B2)
     +           - ZZY*AL(2,K)*(DUDX(2)*D2(K,1) + DUDY(2)*D2(K,2))
C
        BUNEWT(KP+3,K) = BUJT(KP+3,K)+ZZX*AL(1,KP)*(DUDX(1)*D1(KP,1)
     +                 + DUDY(1)*D1(KP,2)) + ZX*AL(2,KP)*(DUDX(1)*
     +                   D2(KP,1) + DUDY(1)*D2(KP,2))
        BUNEWT(KP+3,K) = BUNEWT(KP+3,K)+ZZY*AL(1,KP)*(DUDX(2)*D1(KP,1)
     +                 + DUDY(2)*D1(KP,2)) + ZY*AL(2,KP)*(DUDX(2)*
     +                   D2(KP,1) + DUDY(2)*D2(KP,2))
C
        B1 = BL(1,KPP)*D1(KPP,1) - BL(2,KPP)*D2(KPP,1)
        B2 = BL(1,KPP)*D1(KPP,2) - BL(2,KPP)*D2(KPP,2)
        BUNEWT(KPP+3,K) = BUJT(KPP+3,K) + ZZX*(DUDX(1)*B1 + DUDY(1)*B2)
     +         - AL(1,KPP)*ZX*(DUDX(1)*D1(KPP,1) + DUDY(1)*D1(KPP,2))
     +                                  + ZZY*(DUDX(2)*B1 + DUDY(2)*B2)
     +         - AL(1,KPP)*ZY*(DUDY(2)*D1(KPP,1) + DUDY(2)*D1(KPP,2))
C
C
        B1 = AL(1,KPP)*E1(KPP,1) - BL(1,K)*E1(K,1) + BL(2,K)*E2(K,1)
        B2 = AL(1,KPP)*E1(KPP,2) - BL(1,K)*E1(K,2) + BL(2,K)*E2(K,2)
        BUNEWT(K,K+3) = BUJT(K,K+3) + ZTX*(DUDX(1)*B1 + DUDY(1)*B2)
     +                              + ZTY*(DUDX(2)*B1 + DUDY(2)*B2)
C
        B1 = BL(1,K)*E1(K,1) - BL(2,K)*E2(K,1) + AL(2,KP)*E2(KP,1)
        B2 = BL(1,K)*E1(K,2) - BL(2,K)*E2(K,2) + AL(2,KP)*E2(KP,2)
        BUNEWT(KP,K+3) = BUJT(KP,K+3) + ZTX*(DUDX(1)*B1+DUDY(1)*B2)
     +                                + ZTY*(DUDX(2)*B1+DUDY(2)*B2)
C
        B1 = -AL(1,KPP)*E1(KPP,1) - AL(2,KP)*E2(KP,1)
        B2 = -AL(1,KPP)*E1(KPP,2) - AL(2,KP)*E2(KP,2)
        BUNEWT(KPP,K+3) = BUJT(KPP,K+3)+ZTX*(DUDX(1)*B1+DUDY(1)*B2)
     +                                 +ZTY*(DUDX(2)*B1+DUDY(2)*B2)
C
C
        B1 = BL(1,K)*D1(K,1) - BL(2,K)*D2(K,1)
        B2 = BL(1,K)*D1(K,2) - BL(2,K)*D2(K,2)
        BUNEWT(K+3,K+3) = BUJT(K+3,K+3)+ZTX*(DUDX(1)*B1+DUDY(1)*B2)
     +                                 +ZTY*(DUDX(2)*B1+DUDY(2)*B2)
C
        AX = AL(2,KP)*ZTX
        AY = AL(2,KP)*ZTY
        BUNEWT(KP+3,K+3) = BUJT(KP+3,K+3) - AX*(DUDX(1)*D2(KP,1)
     +                + DUDY(1)*D2(KP,2)) - AY*(DUDX(2)*D2(KP,1)
     +                + DUDY(2)*D2(KP,2))
C
        AX = AL(1,KPP)*ZTX
        AY = AL(1,KPP)*ZTY
        BUNEWT(KPP+3,K+3) = BUJT(KPP+3,K+3) + AX*(DUDX(1)*D1(KPP,1)
     +                 + DUDY(1)*D1(KPP,2)) + AY*(DUDX(2)*D1(KPP,1)
     +                  + DUDY(2)*D1(KPP,2))
C
C
   20 CONTINUE
      END
