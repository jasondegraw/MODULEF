      SUBROUTINE SEWIBY(Z,XDEB,YDEB,NX,NY,DX,DY)
      DIMENSION Z(NX,NY)
C TRACE A Y CONSTANT
C C      COMMON/BOITET/BIDON(4),ZMIN,ZMAX
C CAS TABLEAU Z (NX,NY)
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
      Y=YDEB
      J=NDY-NPY
    1 J=J+NPY
      X=XDEB
      I=NDX
      YAF=FYY(Y)
      ZX=Z(I,J)
      ZAF=FZZ(ZX)
C      CALL MOV3TO(X,YAF,ZAF)
    2 I=I+NPX
      X0=X
      Z0=ZX
      ZAF0=ZAF
      X=X+DX
      ZX=Z(I,J)
      ZAF=FZZ(ZX)
C C      CALL LIGH3(0,0,IFIX((ZAF-ZMIN)/(ZMAX-ZMIN)*15))
      CALL LIN32(X0,Y,Z0,X,Y,ZX,X0,YAF,ZAF0,X,YAF,ZAF)
      IF(I.LT.NFX .AND. NPX.GT.0) GOTO 2
      IF(I.GT.NFX .AND. NPX.LT.0) GOTO 2
      Y=Y+DY
      IF(J.LT.NFY .AND. NPY.GT.0) GOTO 1
      IF(J.GT.NFY .AND. NPY.LT.0) GOTO 1
      END
