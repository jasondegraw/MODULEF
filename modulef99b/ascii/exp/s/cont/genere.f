      SUBROUTINE GENERE (M,NOMGEN,LONG)
C
C***********************************************************************
C     BUT : GENERATION AUTOMATIQUE DE TOUS LES NOMS DE FICHIERS
C           NECESSAIRES AU TRAVAIL A PARTIR D'UN 'NOM GENERIQUE' NOMGEN.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4,IDENTI(13),NOMFIC*72,NOMGEN*72,NOMSD
      INTEGER         M(*)
      DATA            IDENTI /'NOPO','MGRI','MAIL','COOR','BDCL','CTFR',
     .                 'TAEE','BD  ','MATD','BR  ','MATR','BS  ','TAES'/
C
C - - TOUTES LES S.D., SAUF NOPO (QUI EST UNE DONNEE...)
C
      DO 1 NUMSD=3,13
      NOMSD = IDENTI(NUMSD)
      CALL READRE (4,CHAR4 (INCANO ('*NO ',NUMSD,4)),IANOM,18,M,NS)
      CALL READRE (1,CHAR4 (INCANO ('*NI ',NUMSD,4)),IANIV, 1,M,NS)
C
      NIVO   = 0
      IF (NUMSD.EQ.10 .OR. NUMSD.EQ.11 .OR. NUMSD.EQ.13)  NIVO = NIVO+1
      IF (NUMSD.EQ.12)  NIVO = NIVO+2
      M(IANIV) = NIVO
C
      LONGN = 4
      IF (NUMSD.EQ. 8 .OR. NUMSD.EQ.10 .OR. NUMSD.EQ.12)  LONGN = 2
      NOMFIC = NOMGEN(:LONG)//NOMSD(:LONGN)//'.DAT'
      CALL IDNOTA (NOMFIC,M(IANOM))
    1 CONTINUE
C
C - - LES FICHIERS DES TABLEAUX (MUA5-D, MUA5-R OU AMAT6-D, AMAT6-R)
C - - DES MATRICES POUR LE CALCUL DES RESIDUS
C
      IDEC  = 9
      DO 2 NUMSD=34,35
      NOMSD = IDENTI(IDEC)
      CALL READRE (4,CHAR4 (INCANO ('*NO ',NUMSD,4)),IANOM,18,M,NS)
      CALL READRE (1,CHAR4 (INCANO ('*NI ',NUMSD,4)),IANIV, 1,M,NS)
*
      M(IANIV) = 0
      NOMSD    = CHAR4 (INCAPA (NOMSD,'_',3))
      NOMFIC   = NOMGEN(:LONG)//NOMSD//'.DAT'
      CALL IDNOTA (NOMFIC,M(IANOM))
    2 IDEC = IDEC+2
C
      END
