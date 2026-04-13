      SUBROUTINE  ZPUSH(I,MASQ,P1,P2)
C ----------------------------------------------------------------------
C PROGRAMMEUR : E. SALTEL - INRIA - AVRIL 85
      REAL P1(*),P2(*),MASQ(*)
      COMMON /F4D3GB/NC1(4),NC2(4),NCM(4),NCI(4),XM,YM
      INTEGER NC1,NC2,NCM,NCI
C
      DX=P2(1)-P1(1)
      IF(DX)2,1,2
    1 CONTINUE
      XM=P1(1)
      GOTO 7
    2 CONTINUE
      DY=P2(2)-P1(2)
      IF(DY)4,3,4
    3 CONTINUE
      YM=P1(2)
      GOTO 7
    4 CONTINUE
      IF(I-2)6,6,5
    5 CONTINUE
      XM=((MASQ(I)-P1(2))*P2(1)+(P2(2)-MASQ(I))*P1(1))/DY
      GOTO 7
    6 CONTINUE
      YM=((MASQ(I)-P1(1))*P2(2)+(P2(1)-MASQ(I))*P1(2))/DX
    7 CONTINUE
      END
