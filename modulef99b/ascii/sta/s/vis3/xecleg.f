      SUBROUTINE XECLEG(X,Y,IS,HX,HY,LEG,IL)
C ************************************************************
C ECRITUR LEGENDE
C IS=1 ECR.VERTICALE
C IS=0 ECR.HORIZONTALE
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      CHARACTER*(*) LEG
         CALL XTRA(X,Y,0)
      ILL=IABS(IL)
      XT=2.*HY
      XI=(ILL+6)*HX
      IF(IS.EQ.1) GOTO 100
      IF(IL.LT.0) GOTO 1
      CALL XTRA(0.,XT,3)
      CALL XTRA(XI,0.,3)
      CALL XTRA(0.,-XT,3)
      CALL XTRA(-XI,0.,3)
    1 CONTINUE
      XP=3.*HX
      YP=.5*HY
      CALL XCARA(XP,YP,2,LEG,ILL,HX,HY,1.,0.)
      RETURN
  100 CONTINUE
      IF(IL.LT.0) GOTO 2
      CALL XTRA(0.,-XI,3)
      CALL XTRA(XT,0.,3)
      CALL XTRA(0.,XI,3)
      CALL XTRA(-XT,0.,3)
    2 CONTINUE
      XP=.5*HY
      YP=-3.*HX
      CALL XCARA(XP,YP,2,LEG,ILL,HX,HY,0.,-1.)
      END
