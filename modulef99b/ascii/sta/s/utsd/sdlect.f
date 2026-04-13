        SUBROUTINE SDLECT(M,NFSD,NOMSD,NCOMMO,LCOMMO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :   LECTURE DE LA S.D DE NOM NOMSD SOIT SUR UN FICHIER D'ACCES
C -----       DIRECT OU D'ACCES SEQUENTIEL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C        M       : SUPER TABLEAU DE TRAVAIL
C        NOMSD   : NOM DE LA S.D
C        NFSD    : NUMERO DE SUPPORT DE LA S.D
C              <0:        FICHIER D'ACCES DIRECT
C              >0:        FICHIER D'ACCES SEQUENTIEL
C        NCOMMO  : TABLEAU DU COMMON ASSOCIE A LA S.D DE LONGEUR LCOMMO
C **********************************************************************
C   PROGRAMMEUR : B.MULLER   OCTOBRE 1985   INRIA  POSTE  5559
C ......................................................................
      CHARACTER*4 NOMSD,NOM1,CHAR4
      DIMENSION M(*),NCOMMO(*)
  100 FORMAT(1X,' **ERREUR SDLECT:VOUS VOULEZ LIRE UNE S.D DE TYPE ',
     +       A4/,' ALORS QUE LE FICHIER CONTIENT UNE S.D DE TYPE ',A4)
C
C      APPEL DU DESCRIPTEUR DE LA S.D
C      ------------------------------
      IMPRIM = IINFO('I')
      NOPT    = -1
      NBTAB   = LCOMMO / 3
C
C      RESERVATION DE LA PLACE DES DEUX PREMIERS ENREGISTREMENTS
C      ----------------------------------------------------------
      NBTAB1  = NBTAB + 1
      NBTAB2  = NBTAB1 + NBTAB
      CALL SDDESC(M,M,NFSD,NOMSD,NCOMMO,LCOMMO,NBTALU,NOPT)
      IF ( NFSD .GT.0 )  THEN
         REWIND NFSD
         READ(NFSD) LE
         ITRAV   = 0
         CALL READRE(1,':XTB',ITRAV,LE,M,N)
C
C         LECTURE D'UN FICHIER EN ACCES SEQUENTIEL
C         -----------------------------------------
         REWIND NFSD
         READ(NFSD) LE , (M(ITRAV + I -1) ,I = 1,LE)
C
C         LECTURE DU TABLEAU NOMS0
C         -------------------------
         NCSD       = NCOMMO(2)
         CALL READRE(1,CHAR4(NCSD),NCOMMO(3),32,M,N)
         READ(NFSD) LE,(M(NCOMMO(3) + I -1) , I = 1,32)
         NOM1       = CHAR4(M(NCOMMO(3) + 28))
         IF (NOMSD .NE. NOM1) THEN
            WRITE(IMPRIM,100) NOMSD,NOM1
            STOP
         ENDIF
         ITYP    = ITRAV + NBTAB
         DO 110 I = 1,NBTAB
            J         = 3 * I + 1
            NCOMMO(J) = M(ITRAV + I)
  110    CONTINUE
         NBTALU   = M(ITRAV)
         NTASD      = M(NCOMMO(3) + 31)
         NCOMMO(1)  = 2
         IF (NTASD .GT. 0)  THEN
C
C            LECTURE DU TABLEAU NOMS1 ET TABLEAUX ASSOCIES
C            ----------------------------------------------
            NCSD       = NCOMMO(5)
            CALL READRE(1,CHAR4(NCSD),NCOMMO(6),NCOMMO(7),M,N)
              READ(NFSD) LE,(M(NCOMMO(6) + I -1) , I = 1,NCOMMO(7))
            NCOMMO(1)  = NCOMMO(1) + NTASD + 1
            CALL LETASD(M,NFSD,LPAGE,NCOMMO(1),M(NCOMMO(6)),NTASD)
         ENDIF
C
C         LECTURE DES TABLEAUX NOMS2 A NOMS(NBTALU)
C         ------------------------------------------
         DO 120 I = 3,NBTALU
            J         = 3 * I
            IF (NCOMMO(J + 1) .GT. 0) THEN
               NCSD      = NCOMMO(J - 1)
               NTYPE     = M(ITYP + I )
              CALL READRE(NTYPE,CHAR4(NCSD),NCOMMO(J),NCOMMO(J + 1),M,N)
              READ(NFSD) LE,(M(NCOMMO(J) + K - 1) ,
     +                          K = 1,NCOMMO(J + 1))
               NCOMMO(1) = NCOMMO(1) + 1
            ENDIF
  120    CONTINUE
      ELSE
C
C         FICHIER D'ACCES DIRECT
C         -----------------------
         NF        = -NFSD
         IPROT     = 0
         CALL OUVDIR(NF,NBPAGE,LPAGE,IPLEC,IPROT,M)
         NELC      = 1
         READ(NF,REC=2) (N , I =1 ,28),J
         NOM1  = CHAR4(J)
         IF (NOMSD .NE. NOM1) THEN
            WRITE(IMPRIM,100) NOMSD,NOM1
            STOP
         ENDIF
         NCOMMO(1) = 0
         ITRAV   = 0
         CALL READRE(1,':XTB',ITRAV,NBTAB2,M,N)
         CALL ESTASF(M,ITRAV,NBTAB2,NELC,NF,LPAGE,NCOMMO(1))
         DO 210 I = 1,NBTAB
            J         = 3 * I + 1
            NCOMMO(J) = M(ITRAV + I)
  210    CONTINUE
         NBTALU    = M(ITRAV)
C
C        LECTURE DE NOMS0
C        -----------------
         NCSD       = NCOMMO(2)
         CALL READRE(1,CHAR4(NCSD),NCOMMO(3),NCOMMO(4),M,N)
         CALL ESTASF(M,NCOMMO(3),NCOMMO(4),NELC,NF,LPAGE,NCOMMO(1))
         NTASD      = M(NCOMMO(3) + 31)
         IF (NTASD .GT. 0)  THEN
C
C            LECTURE DU TABLEAU NOMS1 ET TABLEAUX ASSOCIES
C            ----------------------------------------------
            NCSD       = NCOMMO(5)
            CALL READRE(1,CHAR4(NCSD),NCOMMO(6),NCOMMO(7),M,N)
            CALL ESTASF(M,NCOMMO(6),NCOMMO(7),NELC,NF,LPAGE,NCOMMO(1))
            CALL LETASD(M,NFSD,LPAGE,NCOMMO(1),M(NCOMMO(6)),NTASD)
         ENDIF
C
C         LECTURE DES TABLEAUX NOMS2 A NOMS(NBTALU)
C         ------------------------------------------
         ITYP    = NBTAB + ITRAV
         DO 220 I = 3,NBTALU
            J         = 3 * I
            IF (NCOMMO(J + 1) .GT. 0)  THEN
               NCSD      = NCOMMO(J - 1)
               NTYPE     = M(ITYP + I)
               CALL READRE(NTYPE,CHAR4(NCSD),NCOMMO(J),
     +                  NCOMMO(J + 1),M,N)
               CALL ESTASF(M,NCOMMO(J),NCOMMO(J + 1),NELC,NF,LPAGE,
     +                  NCOMMO(1))
            ENDIF
  220    CONTINUE
      ENDIF
C
C         ADRESSAGE DES AUTRES TABLEAUX S'ILS EXISTENT
C         ---------------------------------------------
      J1       = NBTALU + 1
      DO 300 I =  J1,NBTAB
         NTYPE    = M(ITYP + I)
         J        = 3 * I
         IF (NCOMMO(J + 1) .LE. 0) GOTO 300
         NCSD     = NCOMMO(J - 1)
         CALL READRE(NTYPE,CHAR4(NCSD),NCOMMO(J),NCOMMO(J + 1),M,N)
  300 CONTINUE
      CALL TUER(':XTB',M)
      END
