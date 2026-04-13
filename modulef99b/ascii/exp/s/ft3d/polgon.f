      SUBROUTINE POLGON(RAYON,ANGLE,NBSEGM)
      REAL  RAYON,ANGLE
      INTEGER  NBSEGM
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT :   DEFINI UN POLYGONE DANS LE PLAN XOY  PAR:
C  ---     LE RAYON ,UN ANGLE,LE NB DE COTES DANS CET ANGLE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL  X1,Y1,X2,Y2,SINUS,COSINU
      DOUBLE PRECISION DELTA
      INTEGER K
C
      IF (NBSEGM.LE.0)RETURN
      DELTA=ANGLE/DBLE(NBSEGM)
      CALL MOV3TO(RAYON,0.,0.)
      X1=RAYON
      Y1=0.
      COSINU=COS(DELTA)
      SINUS=SIN(DELTA)
      DO 1 K=1,NBSEGM,1
        X2=X1*COSINU-Y1*SINUS
        Y2=X1*SINUS+Y1*COSINU
        CALL LIN3TO(X2,Y2,0.)
        X1=X2
        Y1=Y2
1     CONTINUE
      END
