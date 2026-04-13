      CHARACTER*80 FUNCTION KINFO(MOTCLE)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER UNE INFORMATION DE TYPE CHARACTER
C     *** VERSION SUN ***
C
C PARAMETRE D'ENTREE :
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG, INRIA, DECEMBRE 1991
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) MOTCLE
      CHARACTER*80  BUFFER,KTITRE
      CHARACTER*24 STR,FDATE
      CHARACTER*1 MINUSC
      COMMON /TRAVA1/ MTITRE(20),PADTRA(13)
      EQUIVALENCE (MTITRE,KTITRE)
C
C 1. PARTIE PORTABLE
C ------------------
C
C TITRE
      IF (MOTCLE .EQ. 'TITRE') THEN
C        EVITER LES APPELS RECURSIFS
C        WRITE (BUFFER,'(20A4)') MTITRE
C        KINFO = BUFFER
         KINFO = KTITRE
C
C 2. PARTIE NON PORTABLE
C ----------------------
C
C NOM DE LA MACHINE HOTE
      ELSE IF (MOTCLE .EQ. 'MACHINE') THEN
         CALL HOSTNM(KINFO)
C
C DATE DU JOUR (AAMMJJ)
C AA ANNEE, MM MOIS, JJ JOUR
      ELSE IF (MOTCLE .EQ. 'DATE') THEN
         STR = FDATE()
         WRITE (BUFFER,'(I2.2)')
     &   (INDEX('JanFebMarAprMayJunJulAugSepOctNovDec',STR(5:7))+2)/3
         KINFO = STR(23:24) // BUFFER(1:2) // STR(9:10)
C HEURE (HHMMSSFFFFFF)
C HH HEURE DE 00 A 23, MM MINUTE DE 00 A 59, SS SECONDE DE 00 A 59,
C FFFFFF MICROSECONDE, DE 000000 A 999999
      ELSE IF (MOTCLE .EQ. 'HEURE') THEN
         STR = FDATE()
         KINFO = STR(12:13) // STR(15:16) // STR(18:19)
C
C NOM DE L'UTILISATEUR
      ELSE IF (MOTCLE .EQ. 'UTILISATEUR') THEN
         CALL GETLOG(KINFO)
C
C NOM DU FICHIER POBA
      ELSE IF (MOTCLE .EQ. 'POBA') THEN
         CALL GETENVS('MR'//CHAR(0), BUFFER, LEN(BUFFER), LMS)
         KINFO = BUFFER(1:LMS)//'/'
         LMS = LMS + 1
         CALL GETENVS('MM'//CHAR(0), BUFFER, LEN(BUFFER), LMM)
         KINFO(LMS+1:LMS+LMM+1) = BUFFER(1:LMM) // '/'
         LMM = LMS + LMM + 1
         CALL GETENVS('MV'//CHAR(0), BUFFER, LEN(BUFFER), LMS)
         KINFO(LMM+1:) = BUFFER(1:LMS)//'/etc/poba.direct'
C
C PREFIXE DU FICHIER HELP
      ELSE IF (MOTCLE .EQ. 'PRE_HELP') THEN
C          INUTIL
         print*,' MOT CLE obsolete, utiliser "HELP " ou "SYMD "'
         kinfo='OBSOLETE'
C
C PREFIXE DU CATALOGUE TESD (DATA DE TEST)
      ELSE IF (MOTCLE .EQ. 'TESD') THEN
         CALL GETENVS('MR'//CHAR(0), BUFFER, LEN(BUFFER), LMS)
         KINFO = BUFFER(1:LMS)//'/ascii/'
         LMS = LMS + 7
         CALL GETENVS('MV'//CHAR(0), BUFFER, LEN(BUFFER), LMV)
         KINFO(LMS+1:LMS+LMV+8) = BUFFER(1:LMV) // '/s/tesd/'
C
C SUFFIXE DU FICHIER HELP
      ELSE IF (MOTCLE .EQ. 'SUF_HELP') THEN
c        INUTIL
         print*,' MOT CLE obsolete, utiliser "HELP " ou "SYMD "'
         kinfo='OBSOLETE'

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
         IF(MOTCLE.EQ.'SYMD ')THEN
           IF(LMS+6.LE.LEN(KINFO)) KINFO(LMS+1:)='symd.d'
         ELSE
           IF(LMS+5.LE.LEN(KINFO)) KINFO(LMS+1:)='.help'
         ENDIF

C
C BASE DES PROCEDURES
      ELSE IF (MOTCLE .EQ. 'PROC') THEN
         CALL GETENVS('MR'//CHAR(0), BUFFER, LEN(BUFFER), LMS)
         KINFO = BUFFER(1:LMS)//'/'
         LMS = LMS + 1
         CALL GETENVS('MM'//CHAR(0), BUFFER, LEN(BUFFER), LMM)
         KINFO(LMS+1:LMS+LMM+1) = BUFFER(1:LMM) // '/'
         LMM = LMS + LMM + 1
         CALL GETENVS('MV'//CHAR(0), BUFFER, LEN(BUFFER), LMS)
         KINFO(LMM+1:) = BUFFER(1:LMS)//'/etc/proc.direct'
C
C ERREUR
      ELSE
         WRITE (IINFO('I'),1000) MOTCLE
         KINFO = ' '
      END IF
C1000 FORMAT('KINFO : KEYWORD UNKNOWN : ', A)                           #GB
 1000 FORMAT('KINFO : MOT-CLE INCONNU : ', A)                           #F
      END
