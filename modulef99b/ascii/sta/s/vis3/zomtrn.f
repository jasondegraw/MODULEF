      SUBROUTINE ZOMTRN(XMID,YMID,XMAD,YMAD,XMIU,YMIU,XMAU,YMAU)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LA FENETRE DU ZOOM - A PARTIR DES DONNEES UTILISATEUR
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : PL. GEORGE  E. SALTEL  INRIA 1986
C  ...................................................................
      REAL MMX,MMY,MX,MY
C  RENDRE LE RECTANGLE DE MEME PROPORTION QUE LA FENETRE
      MMX = ( XMID + XMAD ) / 2.
      MMY = ( YMID + YMAD ) / 2.
      MX  = ( XMAD - XMID ) / 2.
      MY  = ( YMAD - YMID ) / 2.
      DMX = ( XMAU - XMIU ) / 2.
      DMY = ( YMAU - YMIU ) / 2.
      IF ( MX .EQ. 0. ) THEN
         MX = 1.
      END IF
      HX = DMX / MX
      HY = HX
      IF ( DMY .LT. MY*HY ) THEN
         IF ( MY .EQ. 0. ) MY = 1.
         HY = DMY / MY
         HX = HY
      END IF
      XMIU = MMX - DMX * HX
      XMAU = MMX + DMX * HX
      YMIU = MMY - DMY * HY
      YMAU = MMY + DMY * HY
      END
