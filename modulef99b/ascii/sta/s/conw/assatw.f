      SUBROUTINE ASSATW(M,DM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE ASSATR : ASSEMBLAGE SOUS FORME ATRI D'UNE MATRICE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      DOUBLE PRECISION DM(*)
C
  100 FORMAT(1X,26('*')/' APPEL DE L''ASSEMBLAGE ATRI'
     +      /1X,26('*')/)
  110 FORMAT(' %% REPONSE INCORRECTE')
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-'/)
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')
C
      WRITE (IMPRIM,100)
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVATR(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         WRITE (IMPRIM,300)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
         CALL LIBCAR(NOMFIC)
         NFATRI = 17
         CALL LIBENT(NIATRI)
         CALL TRUNIT (NFATRI)
         CALL OUVRIS(NFATRI,NOMFIC,'UNFORMATTED',0)
C
         CALL LIBENT(ND)
         NFNDL1 = 0
         NINDL1 = 0
         IF ( ND .EQ. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            NFNDL1 = 33
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C        ------  ASSATR  ------
         CALL LIBCAR(NOMFIC)
         NFTAE   = 13
         CALL LIBENT(NITAE)
         CALL TRUNIT (NFTAE)
         CALL OUVRIS(NFTAE,NOMFIC,'OLD,UNFORMATTED',0)
         NOT = 0
         CALL LIBENT(NOT)
C
         NTATRI = 0
         CALL ASSATR(M,NOT,NFTAE,NITAE,NFNDL1,NINDL1,NFATRI,NIATRI,
     +               NTATRI)
         IF ( IMPRE .NE. 0 ) CALL IMATRI(M,NFATRI,NIATRI,IMPRE)
         CALL TUERSD(M,'TAE ',NITAE,1)
         CLOSE(NFDATA)
         CLOSE(NFATRI)
         IF ( ND .EQ. 0 ) CLOSE(NFNDL1)
         CLOSE(NFTAE)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
      END
