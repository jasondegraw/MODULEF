      SUBROUTINE PRE2Q2 (C,F,NPI,U,XNU,DT,IAE,SF,SA,P1,P2,P3,SM9,SMA)
C PROGRAMMEUR : HECHT INRIA
C             : CARDOT INRIA 1985
C ******************************************************
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      DIMENSION  C(2,4),U(2,9),F(31,NPI),SA(4)
      DIMENSION  A(8,4),DX(9,9),DY(9,9),DJ(9),DU(2,2,9),UP(2,9)
      DIMENSION  XN(4),YN(4),FJ(2,4),AX(4),AY(4),F9(2)
      REAL P1,P2,P3,SMA(2),SM9(2)
C ----------------------------------------------------------------------
C
      CALL DQ2DRO(C,F,NPI,A,DX,DY,DJ)
      DO 10 IP=1,NPI
       DO 10 J=1,2
        DU(J,1,IP)=0.D0
        DU(J,2,IP)=0.D0
        UP(J,IP)  =0.D0
        DO 10  I=1,9
         I4=I+4
         UP(J,IP)   = UP(J,IP)   +F(I4,IP)*U(J,I)
         DU(J,1,IP) = DU(J,1,IP) +DX(I,IP)*U(J,I)
         DU(J,2,IP) = DU(J,2,IP) +DY(I,IP)*U(J,I)
   10   CONTINUE
        V9=0
        DO 20 IP=1,NPI
   20    V9=V9-F(13,IP)*DJ(IP)*F(3,IP)
C ......................................................................
C       V9= -  INT SUR E DE W9 = (DIV W17,X)=(DIV W18,Y) SUR E
C
C      CALCUL DES 4 NORMALES EXTERIEURES (XN(I),YN(I))  I=1,4
C ......................................................................
      DO 30 I1=1,4
       I2=MOD(I1,4)+1
       XNE=   C(2,I2) - C(2,I1)
       YNE= - C(1,I2) + C(1,I1)
       XX=XNE*XNE+YNE*YNE
       XX=XX*2./3.
       XN(I1)=XNE/XX
       YN(I1)=YNE/XX
       I4=I1+4
       AX(I1)=A(I4,1)*XN(I1)+A(I4,2)*YN(I1)
       AY(I1)=A(I4,3)*XN(I1)+A(I4,4)*YN(I1)
   30  CONTINUE
C ......................................................................
C
C    VI =  NI W(I+4) + AI W(9)      NI = (XN(I),YN(I))  , AI = (AXE,AYE)
C      I=1,4
C    REMARQUE:
C     LE FLUX DE VI SUR L'ARETE AI = 1 ET EST NUL SUR LES AUTRES ARETES
C       (DIV VI,X)=(DIV VI,Y)=0  SUR E
C    OU:     W(I) = IEME FONCTION DE BASE DU Q2 COMPLET
C ......................................................................
      DO 50 I=1,2
       F9(I)=-SM9(I)/DT
       DO 40 J=1,4
   40   FJ(I,J)=0.D0
       DO 50 IP=1,9
        CDT = F(3,IP)*DJ(IP)/DT
        CNU = F(3,IP)*XNU /DJ(IP)
        F9(I) =    F9(I)    +  UP(I,IP)*F(4+9,IP) * CDT
     +        +  ((  DU(I,1,IP)+DU(1,I,IP))*DX(9,IP) +( DU(I,2,IP)+
     +        DU(2,I,IP))*DY(9,IP)  ) * CNU
        DO 50 J=1,4
         J4=J+4
         FJ(I,J) =FJ(I,J)    +  UP(I,IP)*F(4+J4,IP) * CDT
     +        +  ((  DU(I,1,IP)+DU(1,I,IP))*DX(J4,IP) +( DU(I,2,IP)+
     +        DU(2,I,IP))*DY(J4,IP)  ) * CNU
   50 CONTINUE
      DO 60 J=1,4
   60  SA(J)=FJ(1,J)*XN(J)+FJ(2,J)*YN(J)+AX(J)*F9(1)+AY(J)*F9(2)
C ......................................................................
C
C          P/E = P1 X + P2 Y + P3
C
C ......................................................................
      P1=F9(1)/V9
      P2=F9(2)/V9
      IF(IAE.EQ.0) THEN
       P3 = 0.
      ELSE
       P3 = SF + SA(IAE) - (   SMA(1)*XN(IAE) +SMA(2)*YN(IAE)   )/DT
      END IF
      DO 70 J=1,4
       SA(J)=-SA(J)+P3
   70  CONTINUE
C ......................................................................
C
C    SA(J)=-[(U,VJ)/DT+XNU(GRADU,GRAD VJ)-(DIV VJ,P)] SUR E
C
C ......................................................................
      END
