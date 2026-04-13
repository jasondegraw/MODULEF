      SUBROUTINE ECREF(X,Y,HX,HY)
C ---------------------------------------------------------------
C ***************************************************************
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      COMMON/DREF/NLIGN,EPLEG,KREF(5,20),NBCA(5)
      COMMON/F3DSIM/KTRAC,ZX(4)
      CHARACTER*80 LEG
      IF(NLIGN.LE.0) RETURN
      XGROS=EPLEG/.2
      IGROS=XGROS
      HHY=2.*HY
      YA=Y+HHY
      DO 1 I=1,NLIGN
      YA=YA-HHY
      NBC=NBCA(I)
      WRITE (LEG,'(20A4)') (KREF(I,K),K=1,20)
      CALL QCARA(X,YA,0,LEG,NBC,HX,HY,1.,0.,IGROS)
    1 CONTINUE
      END
