      SUBROUTINE RECHX(X,Y,NU,C,J,REJET,BCOD)
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      DIMENSION NU(3,*),C(2,*),BCOD(*)
      LOGICAL REJET
      REJET=.TRUE.
      DO 2 K=1,3
      I0=NU(K,J)
      I1=NU(MOD(K,3)+1,J)
      I2=NU(MOD(K+1,3)+1,J)
      AX=C(1,I1)-C(1,I2)
      AY=C(2,I1)-C(2,I2)
      SF=(C(2,I0)-C(2,I2))*AX-(C(1,I0)-C(1,I2))*AY
      SM=(Y-C(2,I2))*AX-(X-C(1,I2))*AY
      BCOD(K)=SM/SF
      IF(SF*SM)1,3,3
    3 IF(K.NE.3) GOTO 2
      REJET=.FALSE.
      GOTO 1
    2 CONTINUE
    1 CONTINUE
      END
