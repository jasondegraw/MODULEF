      SUBROUTINE INIAX3
C ***********************************************************
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      COMMON/ZDEFAX/RDON(7),IDON(6)
      COMMON/ZLEGEN/IL,LEG(15),IPL
      COMMON/ZIMPRE/IMPRE,NUOUT
      COMMON/ZAXEZZ/FAC1,FAC2
      COMMON/F3DSIM/NUMER,XCM,YCM,XXF,YYF
      XCM=0.
      YCM=0.
      XXF=0.
      YYF=0.
      FAC1=1.6
      FAC2=.75
      IMPRE=0
      NUOUT=99
      IL=0
      IPL=1
      RDON(1)=0.
      RDON(2)=1.
      RDON(3)=1.
      RDON(4)=1.
      RDON(5)=1.
      RDON(6)=.2
      RDON(7)=1.
      IDON(1)=1
      IDON(2)=1
      IDON(3)=0
      IDON(4)=5
      IDON(5)=10
      IDON(6)=3
      END
