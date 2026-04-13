      SUBROUTINE CIRCL2(XCENTR,YCENTR,RAYON,NBSEGM)
      REAL XCENTR,YCENTR,RAYON
      INTEGER NBSEGM
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : TRACE LA LIGNE DE NBSEGM COTES APPROCHANT LE CERCLE DE CENTRE
C  ---   X YCENTR ET DE RAYON RAYON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      REAL DX,DY,SINA,COSA,X,Y
      INTEGER I
 
      SINA=SIN(6.28318530717959d0/NBSEGM)
      COSA=COS(6.28318530717959d0/NBSEGM)
      DX=RAYON
      DY=0.
      CALL MOV2TO(XCENTR+DX,YCENTR)
      DO 1 I=1,NBSEGM
        X=DX*COSA-DY*SINA
        Y=DX*SINA+DY*COSA
        DX=X
        DY=Y
        CALL LIN2TO(XCENTR+DX,YCENTR+DY)
1     CONTINUE
      END
