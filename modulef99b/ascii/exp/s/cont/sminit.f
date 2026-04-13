      SUBROUTINE SMINIT (SM,TENSEL,NLIG)
C
C***********************************************************************
C     BUT : ECRITURE PAR L'UTILISATEUR DU SECOND MEMBRE SM(NTDL) :
C           --- ON DISPOSE ICI DU VECTEUR TENSEL TEL QUE :
C               POUR J = 1,...,NMAT :
C                    TENSEL (1,J) =  E, MODULE D'YOUNG,
C                    TENSEL (2,J) = NU, COEFFICIENT DE POISSON.
C-----------------------------------------------------------------------
C     PROGRAMMEUR : L'UTILISATEUR...                                   :
C-----------------------------------------------------------------------
C
      DOUBLE PRECISION SM(NTDL),TENSEL(NLIG,NMAT)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFINT/  IBID1,NMAT,CTFIN1(9)
C
C
      END
