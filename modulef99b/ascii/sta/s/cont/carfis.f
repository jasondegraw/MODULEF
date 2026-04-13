      SUBROUTINE CARFIS (M)
C
C***********************************************************************
C     BUT : LECTURE DES DONNEES DEFINISSANT LES CARACTERISTIQUES
C           PHYSIQUES DES MATERIAUX ET L'HYPOTHESE ELASTIQUE CHOISIE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL         AXISYM
      INTEGER         M(*)
      COMMON /CTFPAR/ CTFPA1(12),NOPTIO,CTFPA2(2)
      COMMON /CTFLOG/ CTFLO1,AXISYM,CTFLO2(13)
      COMMON /CTFINT/ IBID1,NMAT,CTFIN1(9)
C
C - - NOMBRE ET NUMEROS DES MATERIAUX
C
      CALL READRE (1,'*NSD',IANDSD,NMAT,M,NSS)
      IF (NMAT.EQ.1)  THEN
         M(IANDSD) = 1
      ELSE
         CALL NUMATE (M,M(IANDSD))
      END IF
C
C - - DONNEES :
C     - AXISYM : VRAI SI LE PROBLEME EST A SYMETRIE DE REVOLUTION
C     - NOPTIO : CONTRAINTES  PLANES, NOPTIO = 1,
C                DEFORMATIONS PLANES, NOPTIO = 2,
C                NOPTIO > 0 : CAS ISOTROPE,
C
      NOPTIO = 1
      IF (.NOT.AXISYM)  CALL LIBENT (NOPTIO)
C
C - - CARACTERISTIQUES PHYSIQUES
C
      NCOL  = 6
      IF (AXISYM)  NCOL = 10
      LTENS = 2*NCOL*NMAT
      CALL READRE (5,'*TEN',IATENS, LTENS,M,NSS)
      CALL READRE (2,'*ENU',IAENU ,2*NMAT,M,NSS)
*
      CALL YOUPOI (M(IATENS),M(IAENU),NCOL)
      CALL IMPCAR (M(IANDSD),M(IAENU))
C
      END
