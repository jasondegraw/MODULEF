      SUBROUTINE CTYVVP(DVVP3,RVVP3,LVVP3,DVVP4,RVVP4,LVVP4)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        UTILITAIRE DE LA SD VVPR
C        ------------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C CHANGEMENT DE TYPE DES TABLEAUX VVP3 ET VVP4 DE LA SD VVPR
C ......................................................................
      REAL RVVP3(LVVP3),RVVP4(LVVP4)
      DOUBLE PRECISION DVVP3(LVVP3),DVVP4(LVVP4)
      DO 1 I = 1 , LVVP3 / 2
        RVVP3(I) = DVVP3(I)
 1    CONTINUE
      DO 2 I = 1 , LVVP4 / 2
        RVVP4(I) = DVVP4(I)
 2    CONTINUE
      END
