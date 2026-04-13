      SUBROUTINE COTASD(M,NTAC,NTASD,NTAB1,IATAB1,LTAB1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  COTASD :  CREER LES TABLEAUX ASSOCIES A UNE SD
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  M       : LE SUPER TABLEAU
C  NTAC    : NOMBRE DE TABLEAU A STOCKER DANS TAB1
C  NTASD   : NOMBRE TOTAL DE TABLEAU ASSOCIE
C  TAB1    : TABLEAU DES CARACTERISTIQUES DES TABLEAUX ASSOCIES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A PERRONNET  PL GEORGE
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
  100 FORMAT(/,' LE TABLEAU',I6,' CONTIENT : ',18A4)
C
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      L     = 22 * NTASD
      LTAB1 = MAX(LTAB1,L)
      CALL READRE(1,CHAR4(NTAB1),IATAB1,LTAB1,M,NS)
      IF ( NTAC .LE. 0 ) RETURN
      IAT = IATAB1 - 1
      DO 1 I=1,NTAC
C       ADRESSAGE ET LECTURE DU IEME TABLEAU
         CALL LECTAB(M,M,M,M,NTY,-1,IA,L,NOMT)
         M(IAT+1) = NOMT
         M(IAT+2) = IA
         M(IAT+3) = L
         M(IAT+4) = NTY
C       LECTURE DES COMMENTAIRES
         CALL LECTUT(4,M(IAT+5),18)
         IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,100) I,(M(IAT+4+K),K=1,18)
         IAT = IAT + 22
    1 CONTINUE
      END
