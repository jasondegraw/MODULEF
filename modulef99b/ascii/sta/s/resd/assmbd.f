      SUBROUTINE ASSMBD(NODL,NDLEL,LVECT,LSUP,B,LB,NDSM,B4,NTDL)
C ...................................................................
C     BUT : ASSEMBLAGE VECTORIEL DES NDSM SECONDS MEMBRES
C     ---
C ...................................................................
C  PARAMETRES D ENTREE :
C  -------------------
C  NDSM   : NOMBRE DE SECONDS MEMBRES
C
C ....................................................................
C
      DIMENSION B(LSUP,NDSM,LB),NODL(LSUP,NDLEL),B4(NDSM,NTDL)
      DOUBLE PRECISION B,B4
      DO 1 NDC = 1,NDSM
      DO 1 J   = 1,NDLEL
CDIR$ IVDEP
      DO 1 LV  = 1,LSUP
         B4(NDC,NODL(LV,J)) = B4(NDC,NODL(LV,J)) +B(LV,NDC,J)
 1    CONTINUE
      END
