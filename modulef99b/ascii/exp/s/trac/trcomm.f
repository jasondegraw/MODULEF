      SUBROUTINE TRCOMM(NS,COOR4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :    MIM ET MAX DU MAILAGE 2D
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  --------------
C  NS     : NOMBRE DE SOMMETS
C  COOR4  : COORDONNEES (2D)
C  ...................................................................
      DIMENSION COOR4(2,*)
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     +                YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
C
      XMAX = - RINFO('GRAND')
      XMIN = - XMAX
      YMAX = XMAX
      YMIN = XMIN
      DO 1 I = 1 , NS
           XMAX =  MAX( COOR4(1,I),XMAX )
           XMIN =  MIN( COOR4(1,I),XMIN )
           YMAX =  MAX( COOR4(2,I),YMAX )
           YMIN =  MIN( COOR4(2,I),YMIN )
    1 CONTINUE
      XMIO(NUMBER) = XMIN
      XMAO(NUMBER) = XMAX
      YMIO(NUMBER) = YMIN
      YMAO(NUMBER) = YMAX
      END
