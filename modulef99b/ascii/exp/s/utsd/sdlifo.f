        SUBROUTINE SDLIFO(M,DM,XM,NFSD,NOMSD,NCOMMO,LCOMMO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :   LECTURE DE LA S.D DE NOM NOMSD SOIT SUR UN FICHIER D'ACCES
C -----        D'ACCES SEQUENTIEL  FORMATTE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C        M       : SUPER TABLEAU DE TRAVAILEN EQUIVALENCE AVEC XM , DM
C        NOMSD   : NOM DE LA S.D
C        NFSD    : NUMERO DE SUPPORT DE LA S.D
C        NCOMMO  : TABLEAU DU COMMON ASSOCIE A LA S.D DE LONGEUR LCOMMO
C **********************************************************************
C   PROGRAMMEUR : B.MULLER   OCTOBRE 1985   INRIA  POSTE  5559
C ......................................................................
      CHARACTER*4 NOMSD,CHAR4,CARA
      DOUBLE PRECISION DM(*)
      DIMENSION M(*),NCOMMO(*),XM(*)
   10 FORMAT( 6 I12)
   20 FORMAT( I8, 18A4/11A4,3I8)
   30 FORMAT( I8 , (A4,3I8,/18A4) )
   60 FORMAT( 20 A4 )
   70 FORMAT( I8 , (18 A4))
   80 FORMAT( I8 , ( 3 A4 , I8 ) )
   86 FORMAT( 5I6)
   87 FORMAT( I8,5I6)
   88 FORMAT( A4,I6)
   89 FORMAT( 2I6)
C
C      APPEL DU DESCRIPTEUR DE LA S.D
C      ------------------------------
      NOPT    = -1
      NBTAB   = LCOMMO / 3
C
C      RESERVATION DE LA PLACE DES DEUX PREMIERS ENREGISTREMENTS
C      ----------------------------------------------------------
      NBTAB1  = NBTAB + 1
      NBTAB2  = NBTAB1 + NBTAB
      ITRAV   = 0
      CALL READRE(1,':XTB',ITRAV,NBTAB2,M,N)
      ITYP    = ITRAV + NBTAB
      CALL SDDESC(M,M(ITRAV),NFSD,NOMSD,NCOMMO,LCOMMO,NBTALU,NOPT)
C
C         LECTURE D'UN FICHIER EN ACCES SEQUENTIEL
C         -----------------------------------------
         REWIND NFSD
         READ(NFSD,10)  LE , (M(ITRAV + I -1) ,I = 1,NBTAB2)
         DO 110 I = 1,NBTAB
            J         = 3 * I + 1
            NCOMMO(J) = M(ITRAV + I)
  110    CONTINUE
         NBTALU   = M(ITRAV)
C
C         LECTURE DU TABLEAU NOMS0
C         -------------------------
         NCSD       = NCOMMO(2)
         CALL READRE(1,CHAR4(NCSD),NCOMMO(3),NCOMMO(4),M,N)
         READ(NFSD,20) LE, (M(NCOMMO(3) + I -1) , I = 1,NCOMMO(4))
         NTASD      = M(NCOMMO(3) + 31)
         NCOMMO(1)  = 2
         IF (NTASD .GT. 0)  THEN
C
C            LECTURE DU TABLEAU NOMS1 ET TABLEAUX ASSOCIES
C            ----------------------------------------------
            NCSD       = NCOMMO(5)
            CALL READRE(1,CHAR4(NCSD),NCOMMO(6),NCOMMO(7),M,N)
            READ(NFSD,30) LE,(M(NCOMMO(6) + I -1) , I = 1,NCOMMO(7))
            NCOMMO(1)  = NCOMMO(1) + NTASD + 1
            CALL LETAFO(M,M,M,M,NFSD,LPAGE,NCOMMO(1),M(NCOMMO(6)),NTASD)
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
               IF (NOMSD .EQ. 'MAIL') THEN
C
C         CAS PARTICULIER POUR LES TABLEAUX MAI3 MAI4 MAIB
C
                 IF (I .EQ. 4)  THEN
C          TABLEAU MAI3 TYPE ENTIER + CARACTERE
                    READ(NFSD,10) LE , (M(NCOMMO(J) +K - 1) ,
     +                K = 1 , 4)
                    NDSD  = M(NCOMMO(J) + 3)
                    NADD1 = NCOMMO(J) + 3
                    READ(NFSD,60) ((M(NADD1 + (K1 - 1) * 32 + K) ,
     +                K = 1 , 32) , K1 = 1 , NDSD)
                  ENDIF
C          TABLEAU MAI4 TYPE HOLLERITH
                  IF ( I .EQ . 5) READ(NFSD,70) LE ,
     +                  (M(NCOMMO(J) + K - 1) ,K  = 1,LE)
C          TABLEAU MAIB TYPE ENTIER ET CARACTERE
                  IF ( I .EQ. 12 ) READ(NFSD,80) LE ,
     +                  (M(NCOMMO(J) + K - 1) ,K  = 1,LE)
C          TABLEAU MAIL TYPE ENTIER ET CARACTERE
                  IF ( I .EQ. 22 ) READ(NFSD,10) LE ,
     +                  (M(NCOMMO(J) + K - 1) ,K  = 1,LE)
                IF((I .EQ. 4) .OR. (I .EQ. 5) .OR. (I .EQ. 12) .OR.
     +             (I .EQ. 22) ) THEN
                       NCOMMO(1) = NCOMMO(1) + 1
                       GOTO 120
                ENDIF
               ELSE IF (NOMSD .EQ. 'MILI' .OR. NOMSD .EQ. 'FORC') THEN
C         SI I = 3 TRAITEMENT ORDINAIRE CAS DU TABLEAU 2
                   IF (I .EQ. 3) GOTO 140
                   IAMIL = NCOMMO(J)
                   IAMI2 = NCOMMO(9)
                   NBSDE = M(IAMI2 + I - 4)
C
C                  A CAUSE DE LA POSSIBILITE DU NOM DANS LE TABLEAU
C                ON LIT LES  TABLEAUX UN PAR UN
                   READ(NFSD,87) LE,(M(IAMIL + JJ),JJ = 0 , 4)
                   JIN = 5
                   IF (M(IAMIL + JIN - 1) .EQ. 1) THEN
                     READ(NFSD,88) CARA,M(IAMIL + 1 + JIN)
                     M(IAMIL + JIN ) = ICHAR4(CARA)
                   ELSE
                     READ(NFSD,89) (M(IAMIL +JJ + JIN ) , JJ = 0 ,1)
                   ENDIF
                   JIN = JIN + 2
                   DO 130 II1 = 2 , NBSDE
                      READ(NFSD,86) (M(IAMIL + JIN + JJ),JJ = 0 ,4)
                      JIN = JIN + 5
                      IF (M(IAMIL + JIN - 1) .EQ. 1) THEN
                        READ(NFSD,88) CARA,M(IAMIL + JIN + 1)
                        M(IAMIL + JIN ) = ICHAR4(CARA)
                      ELSE
                        READ(NFSD,89) (M(IAMIL +JJ + JIN ) , JJ = 0 ,1)
                      ENDIF
                     JIN = JIN + 2
  130              CONTINUE
                   NCOMMO(1) = NCOMMO(1) + 1
                   GOTO 120
  140              CONTINUE
              ENDIF
              IF (NTYPE .EQ. 1) THEN
                 READ(NFSD,*) LE,(M(NCOMMO(J) + K - 1) ,
     +                          K = 1,NCOMMO(J + 1))
              ELSE IF (NTYPE .EQ. 2) THEN
                 READ(NFSD,*) LE,(XM(NCOMMO(J) + K - 1) ,
     +                          K = 1,NCOMMO(J + 1))
              ELSE IF (NTYPE .EQ. 5)  THEN
                 INDIDP  = (NCOMMO(J) + 1) / 2
                 READ(NFSD,*) LE,(DM(INDIDP + K - 1) ,
     +                          K = 1,NCOMMO(J + 1)/2)
              ENDIF
               NCOMMO(1) = NCOMMO(1) + 1
            ENDIF
  120    CONTINUE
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
