      SUBROUTINE HELP(CAR,FICHE,ITEM,*)
C ======================================================================
C BUT : HELP
C ======================================================================
C ENTREE :
C     CAR  : CARACTERE TAPE AU CLAVIER
C            SEULS LES CARACTERES SUIVANTS DECLENCHENT LE HELP
C            'C' 'C' 'H' 'H' '?'
C     FICHE: NOM DU FICHIER CONTENANT LE HELP ( SANS .HELP )
C     ITEM : CHAINE DE CARACTERES POUR LAQUELLE HELP EST DEMANDEE
C     *    : RETOUR SI HELP DEMANDE
C
C POUR CREER LE FICHIER HELP:
C     IL EST CONSEILLE DE FAIRE UN FICHIER HELP PAR EXECUTABLE
C     LE NOM DU FICHIER CONTENANT LE HELP SE TERMINE PAR HELP: TOTO.HELP
C            CECI EST DEPENDANT DE LA MACHINE
C     L'ITEM A DOCUMENTER ET PREFIXE PAR $$ ET COMMENCE A LA COLONNE 1
C        EXEMPLE :  |$$ITEM
C     ON PEUT TERMINER L'IMPRESSION PAR UN $$ EN PREMIERE COLONNE
C     LE FICHIER DOIT OBLIGATOIREMENT SE TERMINER PAR $$EOF
C
C EXEMPLE :
C     |$$ZOOM
C     |                                      MODULEF : MODULE TRC3XX
C     |                                      MISE A JOUR 6 JUIN 1988
C     |                                      J.DUPONT
C     |
C     |  PERMET DE FAIRE UN ZOOM EN CLIQUANT 2 POINTS SUR L'ECRAN
C     |  BLABLABLA ...
C     |$$   <---( FIN DE CE COMMENTAIRE )
C     | ENTRE 2 COMMENTAIRES ON PEUT PLACER N'IMPORTE QUOI
C     | ===== BIDON BIDON BIDON ===============
C     |
C     |$$VUE PRECEDANTE   <--- ( COMMENTAIRE SUIVANT )
C     |   BLA BLA BLA ...
C     . . . . . .
C     |$$EOF
C
C ======================================================================
C     ARDESHIR GOLGOLAB       INRIA MAI 1988
C ======================================================================
C
      CHARACTER*80 NOM,KINFO,CAR*1,LIGNE*150,SUJET*70
      CHARACTER*(*) ITEM,FICHE
C
   10 FORMAT(' >> ERREUR HELP : PAS D''ITEM ENVOYE POUR LE HELP')
   20 FORMAT(' >> ERREUR HELP : FICHIER ',A,' INEXISTANT OU ATTACHE')
   30 FORMAT(A72)
   40 FORMAT(' >> PAS DE HELP POUR : ',A)
   50 FORMAT(1X,A)
C
      IF ( CAR .NE. 'C' .AND. CAR .NE. 'H' .AND. CAR .NE. '?'  .AND.
     +     CAR .NE. 'C' .AND. CAR .NE. 'H' ) RETURN
C
      IMP = IINFO('I')
      L = LENSTR(FICHE)
      IF ( L .EQ. 0 ) THEN
         NOM = ' '
         CALL BIP(1)
         WRITE(IMP,10)
         RETURN 1
      ENDIF
      LIGNE=FICHE(1:L)
C
C      ON UTILISE LE NOUVEAU MOT CLE DE KINFO: "HELP "
       NOM=KINFO('HELP '//LIGNE(1:L))
C
      CALL TRUNIT(NUNITE)
      CALL OUVRIR(NUNITE,NOM,'OLD,SEQUENTIAL,FORMATTED',0,IOSTAT)
C
      IF ( IOSTAT .NE. 0 ) THEN
         CALL BIP(1)
         WRITE(IMP,20) NOM
         CLOSE(NUNITE)
         RETURN 1
      ENDIF
C
      L = LENSTR(ITEM)
      IF ( L .LE. 0 ) THEN
         CALL BIP(1)
         WRITE(IMP,10)
         RETURN 1
      ENDIF
      LIGNE = ' '
C
    2 READ(NUNITE,30) LIGNE
C
      IF ( LIGNE(1:2) .EQ. '$$' ) THEN
         IF ( LIGNE(3:L+2) .EQ. ITEM(1:L) ) GOTO 1
         IF ( LIGNE(3:5) .EQ. 'EOF' ) THEN
            CALL BIP(1)
            WRITE(IMP,40) ITEM(1:L)
            CLOSE(NUNITE)
            RETURN 1
         ENDIF
      ENDIF
      GOTO 2
C
    1 CONTINUE
      WRITE(IMP,50) LIGNE
      READ(NUNITE,30) LIGNE
      IF (LIGNE(1:2) .EQ. '$$' ) THEN
         CLOSE(NUNITE)
         RETURN 1
      ENDIF
      GOTO 1
      END
