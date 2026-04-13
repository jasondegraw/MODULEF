      SUBROUTINE ACABAM (M,NUMSD,ISAUV)
C
C***********************************************************************
C     BUT : EFFACER LA S.D. NOMSD DE NIVEAU NISD DE LA M.C., OU :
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
C           ISAUV, VARIABLE ENTIERE DONT UNE VALEUR POSITIVE PROVOQUE
C                  LA SAUVEGARDE DE LA S.D. AVANT SA DESTRUCTION EN M.C.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR4,IDENTI(13),NCSD,NOM*72,NOMSD
      LOGICAL         OUVERT,PROF,SDEX
      INTEGER         M(*)
      INTEGER         NCCOOR(16),NCTAE(22),NCB(16),NCMUA(19),NCAMAT(22)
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
C - - NUMERO D'UNITE LOGIQUE DU FICHIER LA CONTENANT ET NIVEAU DE 
C     LA S.D.
C
      CALL RETORN (M,NUMSD,NFSD,NISD,SDEX)
C
C - - IDENTIFICATEUR DU TABLEAU DE SAUVEGARDE DE SON COMMUN
C - - SAUVEGARDE (ISAUV > 0) ET EFFACEMENT DE LA M.C.
C
      NCSD = CHAR4 (INCANO (NOMSD,NISD,3))
      NCSD = CHAR4 (INCAPA (NCSD, '%' ,4))
      NCS  = ICHAR4 (NCSD)
      CALL TROUVE (NTY,NCSD,IACSD,LCSD,NUMC,M)
      IF (IACSD.EQ.0)  THEN
         WRITE (IINFO ('I'),'(//''  %% ERREUR ACABAM :''/5X,''LA S.D. ''
     .,A,''  DE NIVEAU '',I2,''  N''''EST PAS EN M.C.'')')  NOMSD,NISD
         CALL ARRET (100)
      END IF
C
      IF (ISAUV.GT.0)  THEN
         IF (NOMSD.EQ.'NOPO')  THEN
            CALL INICSD (M,NOMSD,NISD,NCNOPO,19,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCNOPO,19,NCS,IACS,MMMM)
C                                                            ---- MGRI :
         ELSE IF (NOMSD.EQ.'MGRI')  THEN
            CALL INICSD (M,NOMSD,NISD,NCMGRI,28,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCMGRI,28,NCS,IACS,MMMM)
C                                                            ---- MAIL :
         ELSE IF (NOMSD.EQ.'MAIL')  THEN
            CALL INICSD (M,NOMSD,NISD,NCMAIL,67,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCMAIL,67,NCS,IACS,MMMM)
C                                                            ---- COOR :
         ELSE IF (NOMSD.EQ.'COOR')  THEN
            CALL INICSD (M,NOMSD,NISD,NCCOOR,16,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCCOOR,16,NCS,IACS,MMMM)
            WRITE (NFSD)  LCOO4,(M(IACOO4-1+I),I=1,LCOO4)
C                                                            ---- BDCL :
         ELSE IF (NOMSD.EQ.'BDCL')  THEN
            CALL INICSD (M,NOMSD,NISD,NCBDCL,22,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCBDCL,22,NCS,IACS,MMMM)
C                                                            ---- CTFR :
         ELSE IF (NOMSD.EQ.'CTFR')  THEN
            CALL INICSD (M,NOMSD,NISD,NCCTFR,43,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCCTFR,43,NCS,IACS,MMMM)
C                                                            ---- TAE  :
         ELSE IF (NOMSD.EQ.'TAE ')  THEN
***      PROVISOIREMENT : PAS DE SAUVEGARDE DE TAE CAR ON NE SAIT PAS
***      ECRIRE COMME DES GRANDS LES TABLEAUX TAE5 ET TAE6...
***            CALL INICSD (M,NOMSD,NISD,NCTAE ,22,NCS,IACS)
***            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCTAE ,22,NCS,IACS,MMMM)
            WRITE (IINFO ('I'),'(//''  %% ERREUR ACABAM :''/5X,''ON NE S
     .AIT PAS EFFECTUER LA SAUVEGARDE D''''UNE S.D. TAE...'')')
            CALL ARRET (101)
C                                                            ---- B    :
         ELSE IF (NOMSD.EQ.'B   ')  THEN
            CALL INICSD (M,NOMSD,NISD,NCB   ,16,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCB   ,16,NCS,IACS,MMMM)
            WRITE (NFSD)  LB4  ,(M(IAB4  -1+I),I=1,LB4  )
C                                                            ---- MUA  :
         ELSE IF (NOMSD.EQ.'MUA ')  THEN
            CALL INICSD (M,NOMSD,NISD,NCMUA ,19,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCMUA ,19,NCS,IACS,MMMM)
            WRITE (NFSD)  LMUA5,(M(IAMUA5-1+I),I=1,LMUA5)
C                                                            ---- AMAT :
         ELSE IF (NOMSD.EQ.'AMAT')  THEN
            CALL INICSD (M,NOMSD,NISD,NCAMAT,22,NCS,IACS)
            CALL SDSAUV (M,NOMSD,NFSD,NISD,NCAMAT,22,NCS,IACS,MMMM)
            WRITE (NFSD)  LAMA6,(M(IAAMA6-1+I),I=1,LAMA6)
         END IF
      END IF
C
      CALL BAVARD (IMPRE)
      IF (IMPRE.GT.10)  THEN
         IF (ISAUV.GT.0)  WRITE (IINFO ('I'),'(/5X,''@@@ SAUVEGARDE DE L
     .A S.D. '',A,'' - NIVEAU'',I3,'' - UNITE LOGIQUE'',I3)')
     .                           NOMSD,NISD,NFSD
         WRITE (IINFO ('I'),'(/5X,''@@@ DECHARGEMENT DE LA MEMOIRE CENTR
     .ALE DE LA S.D. '',A,'' - NIVEAU'',I3)')
     .          NOMSD,NISD
         IF (IMPRE.GT.11 .AND. ISAUV.GT.0)  CALL TSTTAB (CHAR4 (NCS),M)
      END IF
C
C - - SUPPRESSION ET FERMETURE DU FICHIER NFSD
C
      CALL TUERSD (M,NOMSD,NISD,1)
      CALL FERMER (NFSD)
C
      END
