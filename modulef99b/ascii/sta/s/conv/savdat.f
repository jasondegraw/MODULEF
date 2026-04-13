      SUBROUTINE SAVDAT(NF,NOM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TESTER SI LE FICHIER NOM EST VIDE ; SI OUI, RETOUR
C  ---     SI NON, DEMANDER A L'UTILISATEUR SI ON DOIT LE VIDER.
C
C  ARGUMENTS : NF  = NUMERO LOGIQUE DU FICHIER
C  ----------  NOM = NOM DU FICHIER
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : JEAN-MARC FOUET  PL GEORGE  F PISTRE
C  ...................................................................
      CHARACTER*(*) NOM
      CHARACTER*4 OUINON,BIDON*1
      LOGICAL ITEST,ISORT
C
      IMPRIM = IINFO('I')
      READ(NF,'(A)',END=1001,ERR=1001) BIDON
C     ---    IL N'EST PAS VIDE (SINON ON SERAIT SORTI PAR END = )   ---
 1002 WRITE (IMPRIM,100) NOM
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 1002
      IF ( ITEST ) GO TO 1001
C     ---    L'UTILISATEUR VEUT CONSERVER LE DEBUT :
C      ON FAIT DES 'READ BIDON' POUR SE POSITIONNER EN FIN DE FICHIER
 1003 READ(NF,'(A)',END=1004) BIDON
      GO TO 1003
 1004 BACKSPACE NF
      RETURN
C     ---   DANS TOUS LES AUTRES CAS, ON SE POSITIONNE AU DEBUT
 1001 REWIND NF
C
C 100 FORMAT(' %%  THE FILE IS NOT EMPTY ! : ',A/                       #GB
C    +       ' --  YOU SCRATCH IT (YES-NO ) ?')                         #GB
C
  100 FORMAT(' %%  LE FICHIER N''EST PAS VIDE ! : ',A/                  #F
     +       ' --  FAUT-IL LE VIDER (OUI-NON) ?')                       #F
C
      END
