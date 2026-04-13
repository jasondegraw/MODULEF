      SUBROUTINE TRSTMM(M,XM,NUMESD,MAI2,MAI3,COOR4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES EXTREMAS REELS DE L'OBJET
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE B.MULLER INRIA 1987
C  ...................................................................
      DIMENSION M(*),XM(*),COOR4(*)
      INTEGER MAI2(*),MAI3(*)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      NUMBER = NUMESD
C      IMPRIM = IINFO('IMPRIMANTE')
      NDIM   = MAI2(1)
C      NCOPNP = MAI2(8)
C      NE     = MAI3(1)
C      NOE    = MAI3(2)
      NP     = MAI3(3)
C     ------   CALCUL DES EXTREMAS : MAILLAGE INITIAL
      XMIN = COOR4(1)
      YMIN = COOR4(2)
      XMAX = XMIN
      YMAX = YMIN
      DO 1 I=2,NP
         XMIN = MIN( XMIN , COOR4( NDIM*(I-1) + 1 ) )
         YMIN = MIN( YMIN , COOR4( NDIM*(I-1) + 2 ) )
         XMAX = MAX( XMAX , COOR4( NDIM*(I-1) + 1 ) )
         YMAX = MAX( YMAX , COOR4( NDIM*(I-1) + 2 ) )
    1 CONTINUE
C     ------   CHARGEMENT DU COMMON :
      XMIO(NUMBER) = XMIN
      XMAO(NUMBER) = XMAX
      YMIO(NUMBER) = YMIN
      YMAO(NUMBER) = YMAX
      END
