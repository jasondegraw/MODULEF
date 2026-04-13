      SUBROUTINE CRCLC2(XCENTR,YCENTR,X,Y,NBSEGM)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : TRACE LA LIGNE DE NBSEGM COTES APPROCHANT LE CERCLE DE CENTRE
C  ---   X YCENTR ET PASSANT PAR X Y
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NBSEGM
      REAL XCENTR,YCENTR,X,Y
      REAL DPI,CENTRE(2),POINT(2)
      DATA DPI/6.283185306/
C
      CENTRE(1)=XCENTR
      CENTRE(2)=YCENTR
      POINT(1)=X
      POINT(2)=Y
      CALL ARC2(DPI,CENTRE,POINT,NBSEGM)
      RETURN
      END
