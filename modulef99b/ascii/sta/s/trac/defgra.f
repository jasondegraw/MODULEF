      SUBROUTINE DEFGRA
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  CHARGER LES COMMON TRGRAX ET TRGRAY ( TRAKOU )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/ TRGRAX /IDEFGR,IMODX,ITRACX,NBINTX,NBSUBX,XLONG,IFORMX,
     +                TAIXX,TAIXY,IQUAD
      COMMON/ TRGRAY /IMODY,ITRACY,NBINTY,NBSUBY,YLONG,IFORMY,
     +                TAIYX,TAIYY
C
      IMODX  = 0
      IMODY  = 0
      ITRACX = 0
      ITRACY = 0
      NBINTX = 3
      NBINTY = 3
      NBSUBX = 5
      NBSUBY = 5
      IFORMX = 1
      IFORMY = 1
      TAIXX = 1.
      TAIXY = 1.
      TAIYX = 1.
      TAIYY = 1.
      XLONG = 0.
      YLONG = 0. 
      IQUAD = 0
      END
