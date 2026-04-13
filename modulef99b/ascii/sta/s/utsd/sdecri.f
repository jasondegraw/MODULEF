      SUBROUTINE SDECRI(M,NFSD,NOMSD,NCOMMO,LCOMMO,NMESD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ECRITURE D'UNE S.D SUR UN FICHIER D'ACCES DIRECT OU
C  ---   D'ACCES SEQUENTIEL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   ---------------------
C    M        : SUPER TABLEAU DE TRAVAIL
C    NFSD     : NUMERO DU SUPPORT DE LA S.D DE NOM NOMSD
C          <0 :        FICHIER EN ACCES DIRECT
C          >0 :        FICHIER EN ACCES SEQUENTIEL
C    NCOMMO   : TABLEAU DE SAUVEGARDE DU COMMON ASSOCIE DE LONGEUR LCOMM
C
C   PARAMETRES DE SORTIE :
C   ---------------------
C    NMESD    : NOMBRE DE MOTS ECRITS
C
C  ...................................................................
C   PROGRAMMEUR : B.MULLER   OCTOBRE  1985   INRIA      POSTE 5559
C  ...................................................................
      CHARACTER*4 NOMSD
      DIMENSION M(*),NCOMMO(*)
C
      NBTAB  = LCOMMO / 3
      NBTAB2 = 2 * NBTAB + 1
      IT     = 0
      CALL READRE(1,':XTB',IT,NBTAB2,M,N)
      NBTAB1 = NBTAB + 1
      DO 100 I = 1,NBTAB
            M(IT + I) = NCOMMO(3 * I + 1)
  100    CONTINUE
C
C      APPEL DU DESCRIPTEUR DE LA S.D
C      -------------------------------
      NOPT   = 1
      ITYP   = IT + NBTAB1
      CALL SDDESC(M,M(ITYP),NFSD,NOMSD,NCOMMO,LCOMMO,NBTAEC,NOPT)
      M(IT)  = NBTAEC
      NESD   = 0
C
C      ACCES DIRECT OU SEQUENTIEL
C      ---------------------------
      IF (NFSD .GT. 0) THEN
C
C         FICHIER EN ACCES SEQUENTIEL
C         ----------------------------
         REWIND NFSD
C
C         ECRITURE DU DESCRIPTEUR DE LS S.D : UN ENREGISTREMENT
C         --------------------------------------------------------
         WRITE(NFSD) NBTAB2, NBTAEC, (M(IT + I) , I = 1 , NBTAB2 - 1)
         NMESD  = NBTAB2 + 1
C
C         ECRITURE DU TABLEAU NOMS0
C         --------------------------
         IASD0  = NCOMMO(3)
         ISD0   = NCOMMO(4)
         WRITE(NFSD) ISD0,(M(IASD0 + I -1) , I  = 1,ISD0)
         NESD   = 2
         NMESD  = NMESD + ISD0 + 1
C
C         PRESENCE DE TABLEAUX ASSOCIES
C         ------------------------------
         NTASD  = M(IASD0 + 31)
         IF (NTASD .GT. 0)  THEN
            ISD1   = NCOMMO(7)
            IASD1  = NCOMMO(6)
C
C            ECRITURE DE NOMS1 ET TRANSFERT DES TABLEAUX ASSOCIES
C            -----------------------------------------------------
            WRITE(NFSD) ISD1,(M(IASD1 + I -1) , I  = 1,ISD1)
            NMESD  = NMESD + ISD1 + 1
            CALL ECTASD(M,NFSD,LPAGE,NESD,M(IASD1),NTASD,NMESD)
            NESD   = NESD + NTASD
         END IF
C
C         ECRITURE DES TABLEAUX NOMS2 A NOMS(NBEC)
C         -----------------------------------------
         DO 110 I  = 3,NBTAEC
            NADD   = 3 * I
            LE     = NCOMMO(NADD + 1)
            IF (LE .GT. 0)  THEN
               WRITE(NFSD) LE,(M(NCOMMO(NADD) + J - 1) , J  = 1,LE)
               NESD   = NESD + 1
               NMESD  = NMESD + LE + 1
            END IF
  110    CONTINUE
      ELSE
C
C        FICHIER EN ACCES DIRECT
C        ------------------------
         NF     = -NFSD
         IPROT  = 0
         CALL OUVDIR(NF,NBPAGE,LPAGE,IDERP,IPROT,M)
C        ------  TABLEAU NOMS0      ------
         NELC   = -1
         CALL ESTASF(M,IT,NBTAB2,NELC,NF,LPAGE,NESD)
         NMESD  = NBTAB2
C
C         ECRITURE DU TABLEAU NOMS0
C         --------------------------
         ISD0    = NCOMMO(4)
         IASD0   = NCOMMO(3)
         CALL ESTASF(M,IASD0,ISD0,NELC,NF,LPAGE,NESD)
         NMESD  = NMESD + ISD0
C
C         ECRITURE DU TABLEAU NOMS1 ET TRANSFERT DES TABLEAUX ASSOCIES
C         -------------------------------------------------------------
         NTASD  = M(IASD0 + 31)
         IF ( NTASD .GT. 0 )  THEN
            ISD1   = NCOMMO(7)
            IASD1  = NCOMMO(6)
            CALL ESTASF(M,IASD1,ISD1,NELC,NF,LPAGE,NESD)
            NMESD  = NMESD + ISD1
            CALL ECTASD(M,NFSD,LPAGE,NESD,M(IASD1),NTASD,NMESD)
         END IF
C
C         ECRITURE DES TABLEAUX NOMS2 A NOMS(NBTAEC)
C         -------------------------------------------
         DO 300 I = 3,NBTAEC
            J     = 3 * I
            LE    = NCOMMO(J + 1)
            IF (LE .GT. 0)  THEN
               IASD    = NCOMMO(J)
               CALL ESTASF(M,IASD,LE,NELC,NF,LPAGE,NESD)
               NMESD   = NMESD + LE
            END IF
  300    CONTINUE
      END IF
      CALL TUER(':XTB',M)
      NCOMMO(1) = NESD
      END
