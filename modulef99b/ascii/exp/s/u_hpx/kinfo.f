      CHARACTER*80 FUNCTION KINFO(MOTCLE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER UNE INFORMATION DE TYPE CHARACTER
C     *** VERSION HP-UX ***
C
C PARAMETRE D'ENTREE :
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 3508
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) MOTCLE
      CHARACTER*4   CHAR4
      CHARACTER*1 MINUSC
      CHARACTER*80  BUFFER,K_D_JO,K_HE,K_UT
      COMMON /TRAVA1/ MTITRE(20),PADTRA(13)
C
C 1. PARTIE PORTABLE
C ------------------
C
C TITRE
      IF (MOTCLE .EQ. 'TITRE') THEN
         WRITE (BUFFER,'(20A4)') MTITRE
         KINFO = BUFFER
C
C 2. PARTIE NON PORTABLE
C ----------------------
C
C NOM DE LA MACHINE HOTE
      ELSE IF (MOTCLE .EQ. 'MACHINE') THEN
         KINFO = 'HP 9000 / 500 (HP-UX)'
C
C DATE DU JOUR (AAMMJJ)
C AA ANNEE, MM MOIS, JJ JOUR
      ELSE IF (MOTCLE .EQ. 'DATE') THEN
         KINFO = K_D_JO()
C
C HEURE (HHMMSSFFFFFF)
C HH HEURE DE 00 A 23, MM MINUTE DE 00 A 59, SS SECONDE DE 00 A 59,
C FFFFFF MICROSECONDE, DE 000000 A 999999
      ELSE IF (MOTCLE .EQ. 'HEURE') THEN
         KINFO = K_HE()
C
C NOM DE L'UTILISATEUR
      ELSE IF (MOTCLE .EQ. 'UTILISATEUR') THEN
         KINFO = K_UT()
C
C NOM DU FICHIER POBA
      ELSE IF (MOTCLE .EQ. 'POBA') THEN
         KINFO = 'POBA.DIRECT'
C 
C PREFIXE DU CATALOGUE TESD (DATA DE TEST)
      ELSE IF (MOTCLE .EQ. 'TESD' ) THEN
         KINFO = ' ' 
C 
C SYMD
C   PATH DES FICHIER HELP: REMPLACE PRE_HELP ET SUF_HELP
C   PATH DES FICHIER SYMD:
c     motcle= "HELP xxxxxx"  avec xxxxxx = nom fichier
c     motcle= "SYMD xxxxxx"  avec xxxxxx = nom fichier
c       ATTENTION AU BLANC SEPARATEUR APRES HELP OU SYMD
      ELSE IF (MOTCLE(1:5) .EQ. 'HELP '
     +     .OR.MOTCLE(1:5) .EQ. 'SYMD ')THEN
         CALL GETENVS('MR'//CHAR(0), BUFFER, LEN(BUFFER), LMS)
         KINFO = BUFFER(1:LMS)//'/ascii/'
         LMS = LMS + 7
         CALL GETENVS('MV'//CHAR(0), BUFFER, LEN(BUFFER), LMV)
         KINFO(LMS+1:) = BUFFER(1:LMV) // '/s/ppad/'
         LMS = LMS+LMV+LEN('/s/ppad/')
         DO 40 I=6,LEN(MOTCLE)
          IF(LMS.GT.LEN(KINFO)) GOTO 40
           LMS = LMS +1
           KINFO(LMS:LMS) = MINUSC(MOTCLE(I:I))
40       CONTINUE
         IF(MOTCLE(1:4).EQ.'SYMD')THEN
           IF(LMS+5.LE.LEN(KINFO)) KINFO(LMS+1:)='symd.d'
         ELSE
           IF(LMS+5.LE.LEN(KINFO)) KINFO(LMS+1:)='.help'
         ENDIF
C
C
C ERREUR
      ELSE
         L = IINFO('I')
         WRITE (L,*) 'KINFO : MOT-CLE INCONNU : ', MOTCLE
         KINFO = ' '
      END IF
      END
