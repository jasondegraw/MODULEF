      SUBROUTINE TRIEDR
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3UT+
C  BUT : TRACE LE TRIEDRE DES 3 AXES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL XMIN,XMAX,YMIN,YMAX,TAILLE

      CALL INQFNT(XMIN,XMAX,YMIN,YMAX)
      TAILLE=MIN(XMAX-XMIN,YMAX-YMIN)/90.
      TAILLE=MAX(0.2,MIN(0.6,TAILLE))
      CALL DRW3TX(TAILLE,0.,0)
      CALL MOV3TO(0.,0.,0.)
      CALL LIN3TO(1.,0.,0.)
      CALL MOV3TO(0.,0.,0.)
      CALL LIN3TO(0.,1.,0.)
      CALL MOV3TO(0.,0.,0.)
      CALL LIN3TO(0.,0.,1.)
c      CALL DRW3TX(0.3,0.,0)
      CALL CTRTXT(0.25,0.5)
      CALL TXT3D('O ',2,0.,0.,0.)
      CALL TXT3D('X ',2,1.,0.,0.)
      CALL TXT3D('Y ',2,0.,1.,0.)
      CALL TXT3D('Z ',2,0.,0.,1.)
      CALL CTRTXT(0.,0.)
      END
