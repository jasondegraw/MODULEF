      SUBROUTINE CRCLCP(XCENTR,YCENTR,X,Y,NBSEGM)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : TRACE (2D) LE POLYGONE DE NBSEGM COTES APPROCHANT LE CERCLE
C  ---   DE CENTRE X(Y)CENTR PASSANT PAR LE POINT X Y
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL XCENTR,YCENTR,X,Y
      INTEGER NBSEGM
      REAL DPI,CENTRE(2),POINT(2)
      DATA DPI/6.283185306/
C
      CENTRE(1)=XCENTR
      CENTRE(2)=YCENTR
      POINT(1)=X
      POINT(2)=Y
      CALL ARC(DPI,CENTRE,POINT,NBSEGM)
      END
