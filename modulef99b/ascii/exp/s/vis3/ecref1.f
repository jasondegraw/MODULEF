      SUBROUTINE ECREF1(X,Y,HX,HY)
C ---------------------------------------------------------------
C ****************************************************************
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      COMMON/DREF1/LIGNE
      CHARACTER*72 LIGNE
      CALL QCARA(X,Y,0,LIGNE,72,HX,HY,1.,0.,1)
      END
