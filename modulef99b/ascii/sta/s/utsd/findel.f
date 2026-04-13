      SUBROUTINE FINDEL(M,NTY,NOMTAB,IA,NFPOBA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RECHERCHE DANS LE COMMON ELFINI QUI CONTIENT LE PREMIER
C  ---   ENREGISTREMENT DU FICHIER ACCES DIRECT NFPOBA DU TABLEAU
C        DE NOM NOMTAB ET RESTAURATION DANS M A L ADRESSE IA
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  M      : SUPER TABLEAU DE TRAVAIL
C  NTY    : TYPE DU TABLEAU
C  NOMTAB : NOM DU TABLEAU
C  PARAMETRE  RESULTAT :
C  -------------------
C  IA    : ADRESSE DANS M DU TABLEAU NOMTAB APRES RESTAURATION
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : M. VIDRASCU  A. PERRONNET    INRIA  JANVIER 1979
C  ....................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*)
      COMMON/ELFINI/NELEXI,NOPAGE,NELFI(254)
  100 FORMAT(/' %% ERREUR FINDEL : LE TABLEAU ',A4,' N''EST PAS ',
     +       'DECRIT DANS LE COMMON ELFINI '/
     +        '    PROBLEME AVEC LE FICHIER ''POBA'' UTILE ICI')
  101 FORMAT(/,' LE TABLEAU  ',A4,' DE ',I6,' MOTS EST RESTAURE DANS'
     +,' M ( PAGES',I5,' A ',I5,' DU FICHIER NFPOBA ',I5,' )')
C
C    CHERCHER LE NOM DU TABLEAU
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      NB = 4 * (NELEXI-1) + 1
      DO 1 I=1,NB,4
         IF ( NELFI(I) .NE. NOMTAB ) GO TO 1
         IA1=I
         GO TO 2
    1 CONTINUE
      WRITE (IMPRIM,100) NOMTAB
      STOP
C
    2 IA  = NELFI(IA1+1)
      L   = NELFI(IA1+2)
C
      CALL READRE(NTY,CHAR4(NOMTAB),IA,L,M,N)
      IF ( N .EQ. 1 ) GO TO 3
C
      NPAG  = NELFI(IA1+3)
      NOPAG = NPAG - 1
      NELFI(IA1+1) = IA
C    LIRE LES L MOTS DU TABLEAU NOMTAB
      CALL OUVDIR(-NFPOBA,NBPPOB,LPAGE,LPLEP0,0,M)
      CALL ESTASF(M,IA,L,1,-NFPOBA,LPAGE,NOPAG)
C
      IF ( IMPRE .GE. 1 ) WRITE (IMPRIM,101) NOMTAB,L,NPAG,NOPAG,NFPOBA
C
    3 RETURN
      END
