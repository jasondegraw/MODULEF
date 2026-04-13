      SUBROUTINE CALBU1 (BUJT)
C ***************************************************************
C
C BUT DU S.P. :
C -------------
C CALCUL DU TERME NON LINEAIRE DE CONVECTION DECENTRE
C (NAVIER STOKES,ELEMENTS FINIS LINEAIRES NON CONFORMES,
C  BASE A DIVERGENCE NULLE)
C
C *****************************************************************
C PROGRAMMEUR   R. TOUZANI    E.P.F.L.     MARS 1985.
C *****************************************************************
C
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      REAL X,Y
C
      COMMON/COMMAT/SCANN,SQANN,SCATN,SQATN,AIRE,USA,USCOT2,
     +              ANX,ANY,ATX,ATY,EPS,X,Y
      COMMON /UPWIND/ SCATGN(3,3),VT1(2,3),VT2(2,3),XL(3),AL(2,3)
C
      DIMENSION EPS(3),IP(3),X(3),Y(3),BUJT(6,*)
     +         ,SCANN(3,3),SQANN(3,3),SCATN(3,3),SQATN(3,3)
     +         ,USCOT2(3),ATX(3),ATY(3),ANX(3),ANY(3)
      DATA IP/2,3,1/
C
      DO 10 K=1,3
C
C ------K = INDICE COLONNE
        KP = IP(K)
        KPP = IP(KP)
        EPSK = EPS(K)
        DO 10 L=1,3
C
C ------L = INDICE LIGNE
          LP = IP(L)
          LPP = IP(LP)
          B1 = (VT2(1,LPP)-VT1(2,L))*(SCATGN(LPP,KPP)*SCANN(LPP,KPP) -
     +                                SCATGN(LPP,K)*SCANN(LPP,K))
     +       + (VT1(1,LP)-VT2(2,LPP))*(SCATGN(LP,KPP)*SCANN(LPP,KPP) -
     +                                 SCATGN(LP,K)*SCANN(LPP,K))
          B2 = (VT2(1,L)-VT1(2,LP))*(SCATGN(L,KPP)*SCANN(L,KPP) -
     +                               SCATGN(L,K)*SCANN(L,K))
     +       + (VT1(1,LPP)-VT2(2,L))*(SCATGN(LPP,KPP)*SCANN(L,KPP) -
     +                                SCATGN(LPP,K)*SCANN(L,K))
          BUJT(K,L) = B1/XL(LPP) - B2/XL(L)
C
          B1 = (VT1(2,LP)-VT2(1,L))*SCATGN(L,K)
     +       + (VT2(2,L)-VT1(1,LPP))*SCATGN(LPP,K)
          B2 = (VT2(1,LPP)-VT1(2,L))*SCATGN(LPP,K)
     +       + (VT1(1,LP)-VT2(2,LPP))*SCATGN(LP,K)
          BUJT(K+3,L) = B1*SCATN(K,L)/XL(L) + B2*SCATN(K,LPP)/XL(LPP)
C
          B1 = (VT2(1,L)-VT1(2,LP))*SCATGN(L,KPP)
     +       + (VT1(1,LPP)-VT2(2,L))*SCATGN(LPP,KPP)
          B2 = (VT2(1,L)-VT1(2,LP))*SCATGN(L,K)
     +       + (VT1(1,LPP)-VT2(2,L))*SCATGN(LPP,K)
          BUJT(K,L+3) = (B1*SCATN(L,KPP) - B2*SCATN(L,K))/XL(L)
C
          B1 = (VT2(1,L)-VT1(2,LP))*SCATGN(L,K)
          B2 = (VT1(1,LPP)-VT2(2,L))*SCATGN(LPP,K)
          BUJT(K+3,L+3) = (B1+B2)*SCANN(L,K)*EPSK*EPS(L)/XL(L)
C
   10 CONTINUE
      END
