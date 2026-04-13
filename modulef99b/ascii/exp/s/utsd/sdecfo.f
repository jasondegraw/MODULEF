      SUBROUTINE SDECFO(M,XM,DM,NFSD,NOMSD,NCOMMO,LCOMMO,NMESD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ECRITURE D'UNE S.D SUR UN FICHIER D'ACCES
C  ---   D'ACCES SEQUENTIEL SOUS FORME FORMATTE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   ---------------------
C    M        : SUPER TABLEAU DE TRAVAIL
C    NFSD     : NUMERO DU SUPPORT DE LA S.D DE NOM NOMSD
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
      DOUBLE PRECISION DM(*)
      DIMENSION M(*),NCOMMO(*),XM(*)
   10 FORMAT( 6 I12 )
   20 FORMAT( I8 , 18A4,/11 A4 , 3 I8)
   30 FORMAT( I8 , (A4 , 3 I8 , / 18 A4) )
   60 FORMAT( 20 A4 )
   70 FORMAT( I8 , (18 A4))
   80 FORMAT( I8 , ( 3 A4 , I8 ) )
   88 FORMAT( I8 , 5I6,/A4,I6)
   89 FORMAT( I8 , 5I6/2I6)
   90 FORMAT(  5I6/A4,I6)
   91 FORMAT(  5I6/2I6)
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
C
C         FICHIER EN ACCES SEQUENTIEL
C         ----------------------------
         REWIND NFSD
C
C         ECRITURE DU DESCRIPTEUR DE LS S.D : UN ENREGISTREMENT
C         --------------------------------------------------------
         WRITE(NFSD,10) NBTAB2, NBTAEC, (M(IT + I) , I = 1 ,
     +                 NBTAB2 - 1)
         NMESD  = NBTAB2
C
C         ECRITURE DU TABLEAU NOMS0
C         --------------------------
         IASD0  = NCOMMO(3)
         ISD0   = NCOMMO(4)
         WRITE(NFSD,20)  ISD0,(M(IASD0 + I -1) , I = 1,ISD0)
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
            WRITE(NFSD,30) ISD1,(M(IASD1 + I -1) , I  = 1,ISD1)
            NMESD  = NMESD + ISD1 + 1
            CALL ECTAFO(M,M,M,M,NFSD,LPAGE,NESD,M(IASD1),NTASD,NMESD)
            NESD   = NESD + NTASD
         END IF
C
C         ECRITURE DES TABLEAUX NOMS2 A NOMS(NBEC)
C         -----------------------------------------
         DO 110 I  = 3,NBTAEC
            NADD   = 3 * I
            LE     = NCOMMO(NADD + 1)
            IF (LE .GT. 0)  THEN
               IREF  = M( ITYP + I - 1)
               IF (NOMSD .EQ. 'MAIL') THEN
C
C         CAS PARTICULIER POUR LES TABLEAUX MAI3 MAI4 MAIB
C
                 IF (I .EQ. 4)  THEN
C          TABLEAU MAI3 TYPE ENTIER + CARACTERE
                    WRITE(NFSD,10) LE , (M(NCOMMO(NADD) +J - 1) ,
     +                J = 1 , 4)
                    NDSD  = M(NCOMMO(NADD) + 3)
                    NADD1 = NCOMMO(NADD) + 3
                    WRITE(NFSD,60) ((M(NADD1 + (J - 1) * 32 + K) ,
     +                K = 1 , 32) , J = 1 , NDSD)
                  ENDIF
C          TABLEAU MAI4 TYPE HOLLERITH
                  IF ( I .EQ . 5) WRITE(NFSD,70) LE ,
     +                  (M(NCOMMO(NADD) + J - 1) ,J  = 1,LE)
C          TABLEAU MAIB TYPE ENTIER ET CARACTERE
                  IF ( I .EQ. 12 ) WRITE(NFSD,80) LE ,
     +                  (M(NCOMMO(NADD) + J - 1) ,J  = 1,LE)
C          TABLEAU MAIL TYPE DOUBLE COMPLEX EN FAIT TYPE ENTIER
                  IF ( I .EQ. 22 ) WRITE(NFSD,10) LE ,
     +                  (M(NCOMMO(NADD) + J - 1) ,J  = 1,LE)
                IF((I .EQ. 4) .OR. (I .EQ. 5) .OR. (I .EQ. 12).OR.
     +              (I .EQ. 22)) THEN
                      NMESD = NMESD + LE + 1
                      NESD = NESD + 1
                      GOTO 110
                ENDIF
               ELSE IF (NOMSD .EQ. 'MILI' .OR. NOMSD .EQ. 'FORC') THEN
C  I = 3 CAS DU TABLEAU 2 CAS ORDINAIRE
C
                   IF (I .EQ. 3) GOTO 130
                   IAMIL = NCOMMO(NADD)
                   IAMI2 = NCOMMO(9)
                   NBSDE = M(IAMI2 + I - 4)
C                  A CAUSE DE LA POSSIBILITE DU NOM DANS LE TABLEAU
C                  ON ECRIT LES  TABLEAUX UN PAR UN
                   IF (M(IAMIL + 4 ) .EQ. 1) THEN
                     WRITE(NFSD,88) LE,(M(IAMIL +JJ ) , JJ = 0 ,6)
                   ELSE
                     WRITE(NFSD,89) LE,(M(IAMIL +JJ ) , JJ = 0 ,6)
                   ENDIF
                   DO 120 II1 = 2 , NBSDE
                      IF (M(IAMIL + 7*II1 -3) .EQ. 1) THEN
                        WRITE(NFSD,90) (M(IAMIL+7*(II1-1)+JJ),JJ = 0,6)
                      ELSE
                        WRITE(NFSD,91) (M(IAMIL+7*(II1-1)+JJ),JJ = 0,6)
                      ENDIF
  120              CONTINUE
                   NESD = NESD + 1
                   NMESD= NMESD + NBSDE*7
                  GOTO 110
  130             CONTINUE
              ENDIF
               WRITE(NFSD,*) LE
               IF (IREF .EQ. 1) THEN
                   CALL ECFLIB(NFSD,IREF,M(NCOMMO(NADD)),XM,DM,LE)
               ELSE IF (IREF .EQ. 2)  THEN
                   CALL ECFLIB(NFSD,IREF,M,XM(NCOMMO(NADD)),DM,LE)
               ELSE IF (IREF .EQ. 5)  THEN
                   CALL ECFLIB(NFSD,IREF,M,XM,
     +                         DM((NCOMMO(NADD)+1)/2),LE/2)
               ENDIF
               NESD   = NESD + 1
               NMESD  = NMESD + LE + 1
            END IF
  110    CONTINUE
      CALL TUER(':XTB',M)
      NCOMMO(1) = NESD
      END
