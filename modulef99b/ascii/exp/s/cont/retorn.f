      SUBROUTINE RETORN (M,NUMSD,NFSD,NISD,SDEXIS)
C
C***********************************************************************
C     BUT : RECUPERATION DES NUMEROS D'UNITE LOGIQUE DE FICHIER ET
C           DE NIVEAU D'UNE S.D. DE GENRE 'NUMSD' ET D'ETAGE GRILLE
C           NIVGRI DONNE PAR /CTFMMG/.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4,IDENTI(13),NOM*72,NOMSD
      LOGICAL         OUVERT,PROF,SDEXIS
      INTEGER         M(*)
      COMMON /CTFPAR/ NTDL,CTFPA1,NE,CTFPA2(11),NIVEAU
      COMMON /CTFLOG/ PROF,CTFLO1(14)
      DATA IDENTI /'NOPO','MGRI','MAIL','COOR','BDCL','CTFR','TAE ',
     .             'B   ','AMAT','B   ','AMAT','B   ','TAE '/
C
      NUMSDI = NUMSD
      IF (NUMSD.GT.33)  NUMSDI = 9
      NOMSD = IDENTI(NUMSDI)
      IF (PROF .AND. (NUMSDI.EQ.9 .OR. NUMSDI.EQ.11))  NOMSD = 'MUA '
      CALL READRE (4,CHAR4 (INCANO ('*NO ',NUMSD,4)),IANOM,18,M,NSS)
      CALL READRE (1,CHAR4 (INCANO ('*NI ',NUMSD,4)),IANIV, 1,M,NSS)
      NISD  = M(IANIV)
C
      NOMSD = CHAR4 (INCANO (NOMSD,NISD,3))
      NOMSD = CHAR4 (INCAPA (NOMSD,'%' ,4))
      CALL TROUVE (NTY,NOMSD,IATC,LTC,NUMC,M)
      SDEXIS = .FALSE.
      IF (IATC.GT.0)  SDEXIS = .TRUE.
C
      IMPRE = IINFO('BAVARD')
      IF (IMPRE.LE.10)  CALL BAVARD (0)
      CALL IDTANO (M(IANOM),NOM)
      INQUIRE (FILE=NOM,OPENED=OUVERT,NUMBER=NFSD)
      IF (.NOT.OUVERT)  THEN
         CALL TRUNIT (NFSD)
         CALL OUVRIS (NFSD,NOM,'UNFORMATTED',0)
      ELSE
         IF (IINFO ('BAVARD').GT.10)  WRITE (IINFO ('I'),'(//'' RETORN :
     . RECUPERATION DU FICHIER :''/1X,A/10X,''UNITE LOGIQUE : '',I5)')
     .       NOM,NFSD
      END IF
      IF (SDEXIS .AND. IINFO ('BAVARD').GT.10)  WRITE (IINFO ('I'),'('' 
     . LA S.D. CORRESPONDANTE EST DEJA EN M.-C.'')')
      IF (IMPRE.LE.10)  CALL BAVARD (IMPRE)
C
      END
