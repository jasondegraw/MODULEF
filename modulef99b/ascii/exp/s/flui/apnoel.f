      SUBROUTINE APNOEL(NE,NOP5,ITNO)
C  **************************************************************
C              SUBROUTINE APNOEL
C
C  BUT: CONSTRUCTION DU TABLEAU ITNO (ASSOCIE A LA S.D.S. NOPO) QUI
C  ---  DONNE,POUR CHAQUE ELEMENT,LA LISTE DE SES SOMMETS(MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DIMENSION NOP5(*),ITNO(*)
      IA=0
      IAA=0
      DO 8 IE=1,NE
      NMAE=NOP5(IAA+2)
      DO 7 K=1,3
    7 ITNO(IA+K)=NOP5(IAA+4+K)
      IA=IA+3
      IAA=IAA+7
      IF(NMAE.EQ.0) GO TO 8
      IAA=IAA+NMAE
    8 CONTINUE
      END
