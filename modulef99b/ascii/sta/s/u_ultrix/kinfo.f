      CHARACTER*80 FUNCTION KINFO(MOTCLE)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER UNE INFORMATION DE TYPE CHARACTER
C     *** VERSION SILICON GRAPHICS (IRIS) ***
C
C PARAMETRE D'ENTREE :
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J.-J. DROUX  ECOLE POLYTECHNIQUE FEDERALE LAUSANNE
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) MOTCLE
      CHARACTER*80  BUFFER,KTITRE
      CHARACTER*24  AUX
      CHARACTER*1 MINUSC
      EXTERNAL FDATE
      COMMON /TRAVA1/ MTITRE(20),PADTRA(13)
      EQUIVALENCE (MTITRE,KTITRE)
C
C 1. PARTIE PORTABLE
C ------------------
C
C TITRE
      IF (MOTCLE .EQ. 'TITRE') THEN
         KINFO = KTITRE
C
C 2. PARTIE NON PORTABLE
C ----------------------
C
C NOM DE LA MACHINE HOTE
      ELSE IF (MOTCLE .EQ. 'MACHINE') THEN
         KINFO(1:25) = 'IRIS ( SILICON GRAPHICS )'
         DO  15  I=26,80
  15        KINFO(I:I) = ' '
C
C DATE DU JOUR (AAMMJJ)
C AA ANNEE, MM MOIS, JJ JOUR
      ELSE IF (MOTCLE .EQ. 'DATE') THEN
         CALL FDATE(AUX)
         KINFO(1:2) = AUX(23:24)
         KINFO(5:6) = AUX(9:10)
         IF ( AUX(5:7).EQ.'Jan' ) THEN
             KINFO(3:4) = '01'
         ELSE IF ( AUX(5:7).EQ.'Feb' ) THEN
             KINFO(3:4) = '02'
         ELSE IF ( AUX(5:7).EQ.'Mar' ) THEN
             KINFO(3:4) = '03'
         ELSE IF ( AUX(5:7).EQ.'Apr' ) THEN
             KINFO(3:4) = '04'
         ELSE IF ( AUX(5:7).EQ.'May' ) THEN
             KINFO(3:4) = '05'
         ELSE IF ( AUX(5:7).EQ.'Jun' ) THEN
             KINFO(3:4) = '06'
         ELSE IF ( AUX(5:7).EQ.'Jul' ) THEN
             KINFO(3:4) = '07'
         ELSE IF ( AUX(5:7).EQ.'Aug' ) THEN
             KINFO(3:4) = '08'
         ELSE IF ( AUX(5:7).EQ.'Sep' ) THEN
             KINFO(3:4) = '09'
         ELSE IF ( AUX(5:7).EQ.'Oct' ) THEN
             KINFO(3:4) = '10'
         ELSE IF ( AUX(5:7).EQ.'Nov' ) THEN
             KINFO(3:4) = '11'
         ELSE IF ( AUX(5:7).EQ.'Dec' ) THEN
             KINFO(3:4) = '12'
         ENDIF
         DO  10  I=7,80
  10        KINFO(I:I) = ' '
C
C HEURE (HHMMSSFFFFFF)
C HH HEURE DE 00 A 23, MM MINUTE DE 00 A 59, SS SECONDE DE 00 A 59,
C FFFFFF MICROSECONDE, DE 000000 A 999999
      ELSE IF (MOTCLE .EQ. 'HEURE') THEN
         CALL FDATE (AUX)
         KINFO(1:2) = AUX(12:13)
         KINFO(3:4) = AUX(15:16)
         KINFO(5:6) = AUX(18:19)
      ELSE IF (MOTCLE .EQ. 'UTILISATEUR') THEN
         CALL GETLOG(KINFO)
         DO  20  I=7,80
  20        KINFO(I:I) = ' '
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
      ELSE IF (MOTCLE .EQ. 'SUF_HELP' ) THEN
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
           IF(LMS+5.LE.LEN(KINFO)) KINFO(LMS+1:)='symd.d'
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
C         KINFO = '/usr/people1/scratch/modulef/d/pro.cat'
C
C ERREUR
      ELSE
         WRITE (IINFO('I'),*) 'KINFO : MOT-CLE INCONNU : ', MOTCLE
         KINFO = ' '
      END IF
      END
