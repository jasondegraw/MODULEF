      SUBROUTINE FONCID(CIDEN,NUMERO,ICODE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. FONCID          (FONCTIONS INTERPRETEES)
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     CHERCHER UN IDENTIFICATEUR DANS LA TABLE DES IDENTIFICATEURS
C
C PARAMETRES D ENTREE :
C     CIDEN   : IDENTIFICATEUR A CHERCHER
C
C PARAMETRES DE SORTIE :
C     NUMERO  : SI ICODE = 0, NUMERO DE L'IDENTIFICATEUR TROUVE
C               SINON,        NUMERO DU DERNIER IDENTIFICATEUR + 1
C     ICODE   : CODE DE RETOUR (VOIR LE S.P. FONERR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 508
C ......................................................................
      PARAMETER (LIDN=8)
      CHARACTER*(*) CIDEN
      CHARACTER*256 MIDN(LIDN)
      COMMON /FONIDN/ MIDN
      COMMON /FONLC / LCI,LCR,LCL,LCC,LCD,LCOPN,LCOPT,LCSYM,LCEXP,LCIDN
C
C INITIALISATIONS
      NUMERO = 1
C
C BOUCLE SUR LA TABLE
      DO 200 IIDN = 1,LCIDN
      IFIN   = 2
C
C RECHERCHE DANS UNE CHAINE DE LA TABLE
  100 IDEB = IFIN
      IFIN = IDEB + INDEX(MIDN(IIDN)(IDEB:256), '|')
      IF (IDEB .LE. IFIN-2) THEN
         IF (CIDEN .EQ. MIDN(IIDN)(IDEB:IFIN-2)) THEN
            ICODE = 0
            RETURN
         END IF
         NUMERO = NUMERO + 1
         GOTO 100
      END IF
  200 CONTINUE
C
C ON N'A PAS TROUVE L'IDENTIFICATEUR
      ICODE = 4
      END
