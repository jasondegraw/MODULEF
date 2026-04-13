      SUBROUTINE TRANR1(XH,YH,ZH,NUMERO,XYZG,XYZOUT)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CALCUL DES COORDONNEES DU POINT TRANSFORME DE XH,YH,ZH PAR
C     ---   APPLICATION DE LA TRANSFORMATION R1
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
      INTEGER NUMERO(6)
      REAL    XH,YH,ZH,XYZG(3,*)
      REAL    XYZOUT(3)
C
      DO 1 I=1,3
         XYZOUT(I) = ( 1. - XH - YH ) * ( 1. - ZH ) * XYZG(I,NUMERO(1))
     +             +             XH   * ( 1. - ZH ) * XYZG(I,NUMERO(2))
     +             +             YH   * ( 1. - ZH ) * XYZG(I,NUMERO(3))
     +             + ( 1. - XH - YH ) *        ZH   * XYZG(I,NUMERO(4))
     +             +             XH   *        ZH   * XYZG(I,NUMERO(5))
     +             +             YH   *        ZH   * XYZG(I,NUMERO(6))
    1 CONTINUE
C
      END
