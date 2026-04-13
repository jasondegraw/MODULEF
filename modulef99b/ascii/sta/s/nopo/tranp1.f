      SUBROUTINE TRANP1(XH,YH,ZH,NUMERO,XYZG,XYZOUT)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CALCUL DES COORDONNEES DU POINT TRANSFORME DE XH,YH,ZH PAR
C     ---   APPLICATION DE LA TRANSFORMATION P1
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  XH,YH,ZH  : COORDONNEES DE REFERENCE
C         NUMERO    : SOMMETS DE L'ELEMENT REEL
C         XYZG(3,*) : COORDONNEES ( TABLEAU GENERAL )
C     OUT :
C     ---
C         XYZOUT(3) : LES COORDONNEES DE L'IMAGE DE XH,YH,ZH
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G.  INRIA 1988
C     .................................................................
      INTEGER NUMERO(4)
      REAL    XH,YH,ZH,XYZG(3,*)
      REAL    XYZOUT(3)
C
      DO 1 I=1,3
         XYZOUT(I) = ( 1. - XH - YH  - ZH ) * XYZG(I,NUMERO(1))
     +             +                   XH   * XYZG(I,NUMERO(2))
     +             +                   YH   * XYZG(I,NUMERO(3))
     +             +                   ZH   * XYZG(I,NUMERO(4))
    1 CONTINUE
C
      END
