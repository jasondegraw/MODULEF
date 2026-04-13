      SUBROUTINE SEWIBX(Z,XDEB,YDEB,NX,NY,DX,DY)
      DIMENSION Z(NX,NY)
C TRACE A X CONSTANT
C C      COMMON/BOITET/BIDON(4),ZMIN,ZMAX
C CAS TABLEAU Z
      NDX=1
      NFX=NX
      NPX=1
      IF(DX.GT.0.) GOTO 10
      NDX=NX
      NFX=1
      NPX=-1
   10 CONTINUE
      NDY=1
      NFY=NY
      NPY=1
      IF(DY.GT.0.) GOTO 20
      NDY=NY
      NFY=1
      NPY=-1
   20 CONTINUE
      X=XDEB
      I=NDX-NPX
    1 I=I+NPX
      Y=YDEB
      J=NDY
      YAF=FYY(Y)
      ZX=Z(I,J)
      ZAF=FZZ(ZX)
C      CALL MOV3TO(X,YAF,ZAF)
    2 J=J+NPY
      Z0=ZX
      Y0=Y
      YAF0=YAF
      ZAF0=ZAF
      Y=Y+DY
      YAF=FYY(Y)
      ZX=Z(I,J)
      ZAF=FZZ(ZX)
C C      CALL LIGH3(0,0,IFIX((ZAF-ZMIN)/(ZMAX-ZMIN)*15))
      CALL LIN32(X,Y0,Z0,X,Y,ZX,X,YAF0,ZAF0,X,YAF,ZAF)
      IF(J.LT.NFY .AND. NPY.GT.0) GOTO 2
      IF(J.GT.NFY .AND. NPY.LT.0) GOTO 2
      X=X+DX
      IF(I.LT.NFX .AND. NPX.GT.0) GOTO 1
      IF(I.GT.NFX .AND. NPX.LT.0) GOTO 1
      END
