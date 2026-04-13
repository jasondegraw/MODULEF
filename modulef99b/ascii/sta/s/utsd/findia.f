      SUBROUTINE FINDIA(NOMT,IA)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECUPERE L ADRESSE IA DU TABLEAU DE NOM NOMT DANS LE SUPER-
C  ---   TABLEAU SI EN ENTREE IA EST < 0
C        SINON RETOUR DIRECT AU PROGRAMME APPELANT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRE D'ENTREE :
C  -------------------
C  NOMT  : NOM DU TABLEAU A RETROUVER
C  PARAMETRE D'ENTREE ET RESULTAT :
C  ------------------------------
C  IA    : ADRESSE DANS M DE CE TABLEAU
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET INRIA  MARS 1979
C  ....................................................................
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/ELFINI/NBTAST,NODEPA,ITA(4,63),NELFI(2)
  100 FORMAT(' %% ERREUR FINDIA : LE TABLEAU ',A4,' N EST PAS SUR LE FIC
     +HIER NFPOBA'/)
C
C    SI IA > 0 RETOUR AU PROGRAMME APPELANT
C
      IF ( IA .GT. 0) GO TO 2
C
C    RECHERCHE DU TABLEAU NOMT PARMI LES TABLEAUX DU FICHIER NFPOBA
C    ITA(1,NT) EST LE NOM DU NT-IEME TABLEAU
C
      DO 1 I=1,NBTAST
         IF ( ITA(1,I) .NE. NOMT ) GO TO 1
         IA = ITA(2,I)
         GO TO 2
    1 CONTINUE
C
      WRITE (IMPRIM,100) NOMT
      STOP
    2 RETURN
      END
