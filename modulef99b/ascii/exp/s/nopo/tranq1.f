      SUBROUTINE TRANQ1(XH,YH,ZH,N,XYZG,XYZOUT)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CALCUL DES COORDONNEES DU POINT TRANSFORME DE XH,YH,ZH PAR
C     ---   APPLICATION DE LA TRANSFORMATION Q1
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  XH,YH,ZH  : COORDONNEES DE REFERENCE
C         N         : SOMMETS DE L'ELEMENT REEL
C         XYZG(3,*) : COORDONNEES ( TABLEAU GENERAL )
C     OUT :
C     ---
C         XYZOUT(3) : LES COORDONNEES DE L'IMAGE DE XH,YH,ZH
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G.  INRIA 1988
C     .................................................................
      INTEGER N(8)
      REAL    XH,YH,ZH,XYZG(3,*)
      REAL    XYZOUT(3)
C
      DO 1 I=1,3
      XYZOUT(I) = ( 1. - XH ) * ( 1 - YH ) * ( 1. - ZH ) * XYZG(I,N(1))
     +          +        XH   * ( 1 - YH ) * ( 1. - ZH ) * XYZG(I,N(2))
     +          +        XH   *       YH   * ( 1. - ZH ) * XYZG(I,N(3))
     +          + ( 1. - XH ) *       YH   * ( 1. - ZH ) * XYZG(I,N(4))
     +          + ( 1. - XH ) * ( 1 - YH ) *        ZH   * XYZG(I,N(5))
     +          +        XH   * ( 1 - YH ) *        ZH   * XYZG(I,N(6))
     +          +        XH   *       YH   *        ZH   * XYZG(I,N(7))
     +          + ( 1. - XH ) *       YH   *        ZH   * XYZG(I,N(8))
    1 CONTINUE
C
      END
