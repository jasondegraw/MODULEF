      SUBROUTINE SMINIU (M,SM)
C
C***********************************************************************
C     BUT : PROBLEMES DE CONTACT/FROTTEMENT :
C           INITIALISATION DU SECOND MEMBRE SM ET DEFINITION DES
C           CHARGEMENTS LINEIQUES REALISEE PAR SOUS-PROGRAMME SMINIT
C           PAR L'UTILISATEUR.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AVRIL 1990                   :
C-----------------------------------------------------------------------
C
      CHARACTER*4      CHAR4
      LOGICAL          AXISYM
      INTEGER          M(*)
      DOUBLE PRECISION SM(NTDL)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFLOG/  CTFLO1,AXISYM,CTFLO2(13)
C
      CALL TROUVE (NTY,'*TEN',IATENS,LTENS,NUMC,M)
      NLIG = 6
      IF (AXISYM)  NLIG = 10
*
      CALL SMINIT (SM,M(IATENS),NLIG)
C
      END
