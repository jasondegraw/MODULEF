      SUBROUTINE KNAXIN
C ************************************************************
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      COMMON/ZAXYZ/NBAX,IP1(10),IP2(10),VAL1(10),VAL2(10),IEC(10),
     +IREF(10),MODG(10),NGRAD(10),NSUB(10),XINT(10),NF(10),XHX(10),
     +XHY(10),XTIR(10),XEP(10),KL(10),KLEG(10,15),IPLA(10),
     +DIREC(10,3)
      COMMON/ZDEFAX/RDON(7),IDON(6)
      NBAX=0
      CALL INIAX3
      DO 1 I=1,10
      IEC(I)=IDON(1)
      IREF(I)=IDON(2)
      MODG(I)=IDON(3)
      NGRAD(I)=IDON(4)
      NSUB(I)=IDON(5)
      NF(I)=IDON(6)
      XINT(I)=RDON(7)
      XHX(I)=RDON(4)
      XHY(I)=RDON(5)
      XTIR(I)=RDON(3)
      XEP(I)=RDON(6)
      IP1(I)=0
      IP2(I)=0
      VAL1(I)=0
      VAL2(I)=0.
      KL(I)=0
      IPLA(I)=1
    1 CONTINUE
      END
