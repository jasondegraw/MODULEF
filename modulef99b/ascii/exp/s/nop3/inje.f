      SUBROUTINE INJE(VOL,VO,J,JCUM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP INJE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     REMPLISSAGE DU TABLEAU DES VOLUMES  (NUM.LOCALE)
C ......................................................................
      DIMENSION VOL(*)
      VOL(J-JCUM)=VO
      END
