      SUBROUTINE ASSECM (M)
C
C***********************************************************************
C     BUT : RESOLUTION D'UN PROBLEME DE CONTACT/FROTTEMENT :
C           DONNEES DES CHARGEMENTS ET CONSTRUCTION DU SECOND MEMBRE
C           CORRESPONDANT (S.D. B-D NO 8).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER         M(*)
C
      IMPRE  = IINFO ('BAVARD')
      IMPRIM = IINFO ('I')
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(1X,72(''&'')/'' ASSECM : ASSEMBLA
     .GE DU SECOND MEMBRE''///)')
C
C - - DONNEES DU CHARGEMENT :
C - - - PAR DENSITES DE FORCES LINEIQUES (PAR REFERENCES),
C - - - PAR FORCES NODALES IMPOSEES :
C - -           - EN DONNEES,
C - -           - DANS LE SOUS-PROGRAMME SMINIT A ECRIRE.
C
      CALL DONNSM (M,NBDELI)
C
C - - ASSEMBLAGE DU SECOND MEMBRE SM : S.D. B-D,
C - - PRISE EN COMPTE DES CHANGEMENTS DE BASE LOCAUX
C - - BLOCAGE DES CONDITIONS AUX LIMITES
C
      CALL SECMR1 (M,NBDELI)
C
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(//'' FIN DU MODULE ASSECM''/1X,72
     .(''&'')/)')
C
      END
