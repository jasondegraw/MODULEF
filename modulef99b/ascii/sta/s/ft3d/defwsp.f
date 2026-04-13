      SUBROUTINE DEFWSP(XX,YY,ZZ,DXX,DYY,DZZ,SC)
      REAL XX,YY,ZZ,DXX,DYY,DZZ,SC
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F33D+
C  BUT : DEFINI UN PAVE DE L'ESPACE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/F3D11/X,Y,Z,DX,DY,DZ,SCL,SCREEN(4),DX18,DY14,DX17,DY13,
     &             DX34,DY26
      REAL X,Y,Z,DX,DY,DZ,SCL,SCREEN,DX18,DY14,DX17,DY13,DX34,DY26
      EXTERNAL PRLPPD
      REAL BIDON(3)
C
      X=XX
      Y=YY
      Z=ZZ
      DX=DXX
      DY=DYY
      DZ=DZZ
      SCL=SC
      CALL PERFGN(17,SCREEN,BIDON,BIDON,0,0,0,0,' ')
      DX18=(SCREEN(2)-SCREEN(1))/2.+0.5
      DY14=(SCREEN(4)-SCREEN(3))/2.+0.5
      DX17=DX18-1.
      DY13=DY14-1.
      DX34=SCREEN(2)-1.
      DY26=SCREEN(4)-1.
      CALL DI(PRLPPD)
      CALL FORMT1
      CALL FENTR2(SCREEN,SCREEN(2),SCREEN(3),SCREEN(4))
      CALL MASQU2(SCREEN,SCREEN(2),SCREEN(3),SCREEN(4))
      CALL DRW3TX(0.3,0.,0)
      CALL PUSH
      CALL PREPAR
      CALL TXT3D('FACE',4,DX18,DY14,0.)
      CALL TXT3D('DROITE',6,0.,DY14,0.)
      CALL TXT3D('DESSUS',6,DX18,0.,0.)
      CALL TXT3D('PERSPECTIVE',11,0.,0.,0.)
      CALL DRW3TX(0.5,0.,0)
      CALL TXT3D('Z',1,DX18, 1.,0.)
      CALL TXT3D('Z',1, 1.,DY14,0.)
      CALL TXT3D('X ',2,DX34,DY14,0.)
      CALL TXT3D('X ',2,DX34,DY13,0.)
      CALL TXT3D('Y',1,DX17,DY26,0.)
      CALL TXT3D('Y',1,DX18,DY26,0.)
      CALL TXT3D('O ',2,DX17,DY14,0.)
      CALL TXT3D('O ',2,DX18,DY14,0.)
      CALL TXT3D('O ',2,DX18,DY13,0.)
      CALL PULL
      END
