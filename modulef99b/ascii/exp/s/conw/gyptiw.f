      SUBROUTINE GYPTIW (M)
C
C***********************************************************************
C     BUT : CAUSIDA ENTRE CREACION DEL FICHIER DE DATAS O EXECUCION
C           EN INTERACTIU, DEL LOGICIAL GYPTIS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL         EXISTE,OC,OCNON
      CHARACTER*80    C*1,NOMDAT,RETORN*10
      INTEGER         M(*)
      COMMON /CTFAIO/ OC,NF0,NFDATA,LENGA,NUMERO
C
C - - FORMATS
C
 1000 FORMAT (5X,'LO FICHIER QUE SE SONA :'/2X,A)
 1001 FORMAT ('  LO FICHIER QUE SE SONA :'/2X,A/5X,'EXISTIS PAS..')
 1002 FORMAT (/5X,'VOSTRA RESPONSA SE POT PAS INTERPRETAR :'/5X,'RESPOND
     .ETZ  _C_  O  _E_  O  _F_')
 1010 FORMAT (5X,'LE FICHIER AYANT POUR NOM :'/2X,A)
 1011 FORMAT ('  LE FICHIER AYANT POUR NOM :'/2X,A/5X,'N''EXISTE PAS..')
 1012 FORMAT (/5X,'VOTRE REPONSE N''EST PAS INTERPRETABLE :'/5X,'REPONDE
     .Z  _C_  OU  _E_  OU  _F_')
C
C - - CAUSIDA DE LENGA, QUESTIONS E EXPLICAS, FONCCION
C
      CALL QUEXG0
      LENGA  = 0
      IW     = IINFO ('I')
      NUMERO = 1
******      CALL RESPON (OC)
      OC = .FALSE.
      IF (.NOT.OC)  LENGA = 10
C
    1 CALL QUEXG0
      NUMERO = 2
      CALL LEGCAR (RETORN)
      C = RETORN(1:1)
C
C - - CREACION DEL FICHIER DE LAS DATAS
C
      IF (C.EQ.'C')  THEN
         NUMERO = 3
         CALL LEGCAR (NOMDAT)
*
    2    INQUIRE (FILE=NOMDAT,EXIST=EXISTE)
         IF (EXISTE)  THEN
            ASSIGN 1010 TO IFORM
            IF (OC)  ASSIGN 1000 TO IFORM
            WRITE (IW,IFORM)  NOMDAT
            NUMERO = 4
            CALL RESPON (OCNON)
            IF (.NOT.OCNON)  THEN
               NUMERO = 3
               CALL LEGCAR (NOMDAT)
               GOTO 2
            END IF
         END IF
*
         CALL TRUNIT (NF0)
         CALL OUVRIS (NF0,' ','SCRATCH',0)
         CALL TRUNIT (NFDATA)
         CALL OUVRIS (NFDATA,NOMDAT,' ',0)
         CALL GYPTII (M)
         CLOSE (NFDATA)
         CLOSE (NF0)
         GOTO 1
C
C - - EXECUCION
C
      ELSE IF (C.EQ.'E')  THEN
         NUMERO = 5
         CALL LEGCAR (NOMDAT)
    3    INQUIRE (FILE=NOMDAT,EXIST=EXISTE)
         IF (.NOT.EXISTE)  THEN
            ASSIGN 1011 TO IFORM
            IF (OC)  ASSIGN 1001 TO IFORM
            WRITE (IW,IFORM)  NOMDAT
            NUMERO = 5
            CALL LEGCAR (NOMDAT)
            GOTO 3
         END IF
         CALL TRUNIT (NFDATA)
         CALL OUVRIS (NFDATA,NOMDAT,'OLD',0)
         CALL LECTEU (NFDATA)
C
         CALL ELASTI (M)
         CLOSE (NFDATA)
         IR = IINFO ('LECTEUR INITIAL')
         CALL LECTEU (IR)
         GOTO 1
C
C - - ERROR
C
      ELSE IF (C.NE.'F')  THEN
         ASSIGN 1012 TO IFORM
         IF (OC)  ASSIGN 1002 TO IFORM
         WRITE (IW,IFORM)
         GOTO 1
      END IF
C
      END
