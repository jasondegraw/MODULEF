      SUBROUTINE MATREL (M)
C
C***********************************************************************
C     BUT : PROBLEMES DE CONTACT/FROTTEMENT :
C           CALCUL DES MATRICES DE RAIDEUR ELEMENTAIRES,
C           PREPARATION DU CALCUL DES CONTRAINTES ELEMENTAIRES,
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, MARS 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*72     NOPOBA
      LOGICAL          AXISYM,EXISTE,OC,SDEX
      INTEGER          IOPT(4),M(*),NOREFD(1)
      DOUBLE PRECISION EFGAM(1),EFOMEG(1),EPSZER(1),ERO(1),SIGZER(1),
     +    DL1(1),DL2(1)
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1(10),NOPTIO,CTFPA2(2)
      COMMON /CTFLOG/  CTFLO1,AXISYM,CTFLO2(13)
      COMMON /CTFINT/  CTFIN1,NMAT,CTFIN2(9)
      COMMON /CTFAIO/  OC,CTFAI1,NFDATA,CTFAI2,NUMERO
C
 1000 FORMAT (/'  LO FICHIER QUE SE SONA :'/2X,A/5X,'EXISTIS PAS...')
 1001 FORMAT (/'  LE FICHIER AYANT POUR NOM :'/2X,A/5X,'N''EXISTE PAS...
     .'/)
      IMPRE  = IINFO ('BAVARD')
C
C - - CONSTRUCTION DE LA S.D. TAE :
C - -    1 - MATRICES DE RAIDEUR ELEMENTAIRES,
C - -    2 - TABLEAUX DES CONTRAINTES ELEMENTAIRES
C
      NTHELA  = 0
      NBREFD  = 0
      NOREFD(1)  = 0
      NDSM    = 1
      IOPT(1) = 0
      IOPT(2) = 1
      IOPT(3) = 0
      IOPT(4) = 1
      NTTAEE  = 0
      NL      = 0
      NFB0    = 0
      NIB0    = 0
      NFNDL1  = 0
      NINDL1  = 0
      NAXIS   = 0
      NFPOBA  = 0
      IF (AXISYM)  THEN
         NAXIS  =  1
         NFPOBA = -1
         KKK    = IINFO ('INTERACTIVITE')
         IF (KKK.NE.0)  THEN
            CALL LECTEU (IINFO ('LECTEUR INITIAL'))
            CALL QUEXCO
            CALL NBIP (1)
            NUMERO = 1
            CALL LEGCAR (NOPOBA)
    1       INQUIRE (FILE=NOPOBA,EXIST=EXISTE)
            IF (.NOT.EXISTE) THEN
               ASSIGN 1001 TO IFORM
               IF (OC)  ASSIGN 1000 TO IFORM
               WRITE (IINFO ('I'),IFORM)  NOPOBA
               CALL LEGCAR (NOPOBA)
               GOTO 1
            END IF
            CALL OUVRIS (-NFPOBA,NOPOBA,'OLD,DIRECT',0)
            CALL LECTEU (NFDATA)
         END IF
      END IF
C
      CALL TROUVE (NTY,'*NSD',IANDSD,LNSD,NUMC,M)
      CALL TROUVE (NTY,'*TEN',IATENS,LTEN,NUMC,M)
      CALL RETORN (M,3,NFMAIL,NIMAIL,SDEX)
      CALL RETORN (M,4,NFCOOR,NICOOR,SDEX)
      CALL RETORN (M,7,NFTAEE,NITAEE,SDEX)
C
      CALL BAVARD (0)
C
      CALL ELASCT (M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NMAT,M(IANDSD),NBREFD,
     .             NOREFD,NAXIS,NOPTIO,ERO,M(IATENS),EFOMEG,EFGAM,
     .             EPSZER,SIGZER,NDSM,NFTAEE,NITAEE,NTTAEE,IOPT,NL,DL1,
     .             DL2,NNTAE,NFPOBA,NTHELA,NFB0,NIB0,NFNDL1,NINDL1)
C
      CALL BAVARD (IMPRE)
      CALL FERMER (1)
C
      END
