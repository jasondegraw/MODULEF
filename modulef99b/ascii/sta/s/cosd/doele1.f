      SUBROUTINE DOELE1(M,XM,NMTMAX,NFMAIL,NIMAIL,NMAI,IAMAI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  DOELE1 : CREATION DES TABLEAUX MAIL ET COOR DE LA SD MAIL ET COOR
C  ------   NOPO N'EXISTE PAS ( NOPOEX = 0 )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C   M,XM   : LE SUPER TABLEAU
C   NMTMAX : NOMBRE DE MOTS MAX POUR STOCKER LES COEFFICIENTS DES
C            TABLEAUX ASSOCIES A UN ELEMENT
C   NFMAIL : NUMERO DE FICHIER SI STOCKAGE DE LA SD MAIL
C   NIMAIL : NIVEAU DE LA SD MAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DANIELE LEROY IRIA 39 63 55 59
C  ...................................................................
      CHARACTER*4 CHAR4,NELD,NELD2,NELC,NELC2
      DIMENSION M(*),XM(*),MCMAIL(67)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,
     +       NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     +       NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     +       NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     +       NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     +       NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     +       NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     +       NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     +       NMAIL,IAMAIL,LMAIL
      EQUIVALENCE(MCMAIL(1),NEMAIL)
 5090 FORMAT(/,' %% ERREUR DOELE1 : SUPER-TABLEAU M TROP PETIT '/)
C
      IMPR1  = ABS(IMPRE)
      NE     = M(IAMAI3)
      NCACAR = M(IAMAI2+6)
      NOPFI  = M(IAMAI2+11)
      NCOPNP = M(IAMAI2+7)
C
C
C    ON ADRESSE UN TABLEAU NMAIL   ( MAXTAM PUIS AJUSTAGE )
C
      CALL MAXTAM(M,IAMAIL,LMAIL)
      CALL READRE(7,CHAR4(NMAIL),IAMAIL,LMAIL,M,NRET)
      LMAILS = LMAIL
      IMAILS = IAMAIL
      IF (NOPFI .NE. 0) THEN
C
C    OUVERTURE D'UN FICHIER TAMPON
C
         CALL TRUNIT (NFDATA)
         CALL OUVRIS(NFDATA,' ','SCRATCH,UNFORMATTED',0)
         REWIND(NFDATA)
      ENDIF
C
      NMMAEL = 0
C
C    ******************************************************************
C    BOUCLE SUR LES ELEMENTS
C    ******************************************************************
C    IAM  : ADRESSE COURANTE DANS LE TABLEAU MAIL
C
      IAM = IMAILS - 1
      DO 52 I=1,NE
         IF(IMPR1.LE.8.AND.I.GT.10) IMPR1=MIN(7,IMPR1)
         IF(NOPFI.NE.0 .AND. NFMAIL.NE.0) IAM = IMAILS - 1
         IAM1 = IAM
C
C    ----------------------------------------------------------------
C    MAILLAGE DONNE PAR CARTES
C    ----------------------------------------------------------------
C    NUMERO DE L'ELEMENT , TYPE , CODE FRONTALIER ,
C    NUMERO DE SOUS-DOMAINE , NOMBRE DE TABLEAU A LUI ASSOCIER  ,
C    CODE AUTRES CARACTERISTIQUES
C
      IF ( NCACAR .EQ. 1 ) THEN
         CALL LECTUT(1,M(IAM+1),6)
         CALL LIBENT(NNO)
         CALL LECTUT(1,M(IAM+8),NNO)
         M(IAM+7) = NNO
         NN2     = 7
      ELSE IF ( NCACAR .EQ. 0 ) THEN
         CALL LECTUT(1,M(IAM+1),5)
         CALL LIBENT(NNO)
         NTALIR=M(IAM+5)
         M(IAM+5)=M(IAM+5)+1
         CALL LECTUT(1,M(IAM+7),NNO)
         M(IAM+6) = NNO
         NN2      = 6
      ELSE
         STOP
      END IF
C
      NMAE=M(IAM+3)
      ICTEL=M(IAM+2)
      IAM=IAM+NN2+NNO
      IF ( NCOPNP .EQ. 0 ) THEN
         CALL LIBENT(NPO)
         CALL LECTUT(1,M(IAM+2),NPO)
         M(IAM+1) = NPO
         IAM=IAM+1+NPO
      END IF
      IAM = IAM + 1
C
C    LECTURE DES TABLEAUX ASSOCIES A L ELEMENT DANS LES 2 CAS
C    ---------------------------------------------------------
         IF ( NTALIR .GT. 0 ) THEN
            IMM=M(IAMAII-1+ICTEL)+IAMAIJ
C           IMM POINTE SUR LE 1-ER MOT DU 1-ER TABLEAU
            DO 33 J=1,NTALIR
               NTTE=M(IMM)
               NITE=M(IMM+1)
               LL=1
               DO 32 JJ=1,NITE
                  LL=LL*M(IMM+1+JJ)
   32          CONTINUE
               CALL LECTAB(M,M,M,M,NTTE,1,IAM,LL,JN)
               IAM = IAM + LL
               IMM=IMM+2+NITE
   33       CONTINUE
         END IF
         IF ( NMAE .NE. 0 ) THEN
            CALL LECTUT(1,M(IAM),NMAE)
         END IF
C      CONTROLE PREVENTIF ET APPROCHE DE DEPASSEMENT
         LMAIL = IAM - IAM1 + 1
         IF ( LMAIL .GT. LMAILS ) THEN
            WRITE (IMPRIM,5090)
            STOP
         END IF
         IAM = IAM + NMAE
         N   = IAM - IAM1 + 1
         NMMAEL = MAX(NMMAEL,N)
         IAM = IAM - 1
         IF ( NOPFI .EQ. 0 ) GO TO 52
         WRITE(NFDATA) N,(M(IAM1+II),II=1,N)
   52 CONTINUE
C
C    AJUSTAGE DU NOMBRE DE MOTS DE MAIL
C    ----------------------------------
      LMAIL = IAM - IMAILS + 1
      IF ( NOPFI .EQ. 1 ) THEN
         LMAIL  = NMMAEL
         NEMAIL = NEMAIL + NE
                          ELSE
         M(IAMAI2+9)  = NMMAEL
         M(IAMAI2+10) = LMAIL
         IAMAI = 0
      END IF
      IAMAIL = IMAILS
      CALL READRE(7,CHAR4(NMAIL),IAMAIL,LMAIL,M,NRET)
      CALL SDSAUV(M,'MAIL',NFMAIL,NIMAIL,MCMAIL,67,NMAI,IAMAI,
     +                  NMELMA)
      IF (NOPFI .NE. 0) THEN
        REWIND(NFDATA)
        DO 54 J =  1 ,NE
          READ(NFDATA) LE ,(M(IAMAIL +I - 1) ,I = 1 ,LE)
          WRITE(NFMAIL) LE ,(M(IAMAIL +I - 1) ,I = 1 ,LE)
   54   CONTINUE
        CLOSE(NFDATA)
      ENDIF
      END
