      SUBROUTINE DEPL2(HX,HY,IREF,HMX,HMY)
C ***********************************************************
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      HMX=0.
      HMY=HY
      IF(IREF.LT.0) GOTO 2
      RETURN
    2 CONTINUE
      HMX=HY
      HMY=0.
      END
