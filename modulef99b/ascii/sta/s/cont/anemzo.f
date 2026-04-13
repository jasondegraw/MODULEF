      SUBROUTINE ANEMZO (M,NUMSD)
C
C***********************************************************************
C     BUT : CHARGER LA S.D. NOMSD DE NIVEAU NISD EN M.C., OU :
C           NUMSD, VARIABLE ENTIERE, IDENTIFIANT LE TYPE DE LA S.D.
C                  TRAITEE PAR SON NUMERO :
C                  NUMERO :                    NOM NOMSD DE S.D. :
C                  --------                    -------------------
C                        1                                  NOPO
C                        2                                  MGRI
C                        3                                  MAIL
C                        4                                  COOR
C                        5                                  BDCL
C                        6                                  CTFR
C                        7                                  TAE
C                        8                                  B   -D
C                        9                        MUA -D OU AMAT-D
C                       10 (A)                              B-R
C                       11 (B)                    MUA -R OU AMAT-R
C                       12 (C)                              B-S
C                       13 (D)                              TAE-S
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4,IDENTI(13),NOM*72,NOMSD
      LOGICAL         OUVERT,PROF,SDEX
      INTEGER         M(*)
      INTEGER         NCCOOR(16),NCTAE (22),NCB   (16),NCMUA (19),
     .                NCAMAT(22)
      COMMON /ALNOPO/ NCNOPO(19)
      COMMON /ALMGRI/ NCMGRI(28)
      COMMON /ALMAIL/ NCMAIL(67)
      COMMON /ALCOOR/ NECOOR,ALCOO1(13),IACOO4,LCOO4
      COMMON /ALBDCL/ NCBDCL(22)
      COMMON /ALCTFR/ NCCTFR(43)
      COMMON /ALTAE / NETAE ,ALTAE1(21)
      COMMON /ALB   / NEB   ,NB0  ,IAB0  ,LB0  , NB1  ,IAB1  ,LB1  ,
     .                       NB2  ,IAB2  ,LB2   ,NB3  ,IAB3  ,LB3  ,
     .                       NB4  ,IAB4  ,LB4
      COMMON /ALMUA / NEMUA ,NMUA0,IAMUA0,LMUA0, NMUA1,IAMUA1,LMUA1,
     .                       NMUA2,IAMUA2,LMUA2, NMUA3,IAMUA3,LMUA3,
     .                       NMUA4,IAMUA4,LMUA4, NMUA5,IAMUA5,LMUA5
      COMMON /ALAMAT/ NEAMAT,ALAMA1(19),IAAMA6,LAMA6
      COMMON /CTFLOG/ PROF,CTFLO1(14)
      EQUIVALENCE     (NECOOR,NCCOOR(1)),(NETAE ,NCTAE (1)),
     .                (NEB   ,NCB   (1)),(NEMUA ,NCMUA (1)),
     .                (NEAMAT,NCAMAT(1))
      DATA IDENTI /'NOPO','MGRI','MAIL','COOR','BDCL','CTFR','TAE ',
     .             'B   ','AMAT','B   ','AMAT','B   ','TAE '/
C
      IMPRE = IINFO ('BAVARD')
      IF (IMPRE.LE.10)  CALL BAVARD (0)
C
C - - NOM DE LA S.D.
C
      NOMSD = IDENTI(NUMSD)
      IF (PROF)  THEN
         IF (NUMSD.EQ.9 .OR. NUMSD.EQ.11)  NOMSD = 'MUA '
      END IF
C
C - - NUMERO D'UNITE LOGIQUE DU FICHIER LA CONTENANT ET NIVEAU 
C     DE LA S.D.
C
      CALL RETORN (M,NUMSD,NFSD,NISD,SDEX)
C
C - - RESTAURATION EN M.C.
C
      REWIND NFSD
      IF (NOMSD.EQ.'NOPO')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCNOPO,19,NCS,IACS)
      ELSE IF (NOMSD.EQ.'MGRI')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCMGRI,28,NCS,IACS)
      ELSE IF (NOMSD.EQ.'MAIL')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCMAIL,67,NCS,IACS)
      ELSE IF (NOMSD.EQ.'COOR')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCCOOR,16,NCS,IACS)
         READ (NFSD)  LCOO4,(M(IACOO4-1+I),I=1,LCOO4)
      ELSE IF (NOMSD.EQ.'BDCL')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCBDCL,22,NCS,IACS)
      ELSE IF (NOMSD.EQ.'CTFR')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCCTFR,43,NCS,IACS)
      ELSE IF (NOMSD.EQ.'TAE ')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCTAE ,22,NCS,IACS)
      ELSE IF (NOMSD.EQ.'B   ')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCB   ,16,NCS,IACS)
         READ (NFSD)  LB4  ,(M(IAB4  -1+I),I=1,LB4  )
      ELSE IF (NOMSD.EQ.'MUA ')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCMUA ,19,NCS,IACS)
         READ (NFSD)  LMUA5,(M(IAMUA5-1+I),I=1,LMUA5)
      ELSE IF (NOMSD.EQ.'AMAT')  THEN
         CALL SDREST (M,NOMSD,NFSD,NISD,NCAMAT,22,NCS,IACS)
         READ (NFSD)  LAMA6,(M(IAAMA6-1+I),I=1,LAMA6)
      END IF
C
      CALL BAVARD (IMPRE)
      IF (IMPRE.GT.10)  THEN
         WRITE (IINFO ('I'),'(/5X,''@@@ CHARGEMENT EN MEMOIRE CENTRALE D
     .E LA S.D. '',A,'' - NIVEAU'',I3)')
     .          NOMSD,NISD
         IF (IMPRE.GT.11)  CALL TSTTAB (CHAR4 (NCS),M)
      END IF
C
      END
