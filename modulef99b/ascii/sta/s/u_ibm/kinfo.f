      CHARACTER*80 FUNCTION KINFO(MOTCLE)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER UNE INFORMATION DE TYPE CHARACTER
C     *** VERSION IBM ***
C
C PARAMETRE D'ENTREE :
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PASCAL JOLY ; PARIS 6 336 25 25 POSTE 4410
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
COGS UPDATE  BY  : E. PRIOLO  - OGS - TRIESTE (ITALY)  SEPTEMBER 1987
COGS QUERY INFORMATION ON TIME AND DATE DIRECTLY FROM VM/370 SYSTEM,
COGS TROUGHT THE CMSCMD SUBROUTINE.
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) MOTCLE
      CHARACTER*4   CHAR4
      CHARACTER*80  BUFFER
      CHARACTER*1 MINUSC
      LOGICAL*1 DATE(26),HEURE(14)
      INTEGER*2 C
      COMMON /TRAVA1/ MTITRE(20),NDATE(2),NOMCRE(6),IFILL(5)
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
COGS Update 16.09.87
COGS     KINFO = 'NAS9080 OU AMDAHL V7'
         KINFO = 'IBM/4381-VM/CMS'
COGS End update
C DATE DU JOUR (AAMMJJ)
C AA ANNEE, MM MOIS, JJ JOUR
      ELSE IF (MOTCLE .EQ. 'DATE') THEN
COGS Update 16.09.87
COGS     C = 1
COGS     CALL DATIME(C,DATE,X,X,X,X,X,X,HEURE,X)
COGS     WRITE (BUFFER,'(26A1)') DATE
COGS     KINFO = BUFFER
C        To get time and date from VM System .
C        Two lines will be stacked , only the second containing time
C        and date will be kept to decode interesting information.
      CALL CMSCMD('QUERY TIME (STACK LIFO',IRC,NSTACK)
      READ(*,'(A)') BUFFER
      READ(*,'(A)') BUFFER
      KINFO=BUFFER(38:39)//BUFFER(32:33)//BUFFER(35:36)
COGS End update
C
C HEURE (  HH.MM.SS. CC)
C HH HEURE DE 00 A 23, MM MINUTE DE 00 A 59, SS SECONDE DE 00 A 59,
C  CC CENTIEME DE SECONDE DE  00 A 99
      ELSE IF (MOTCLE .EQ. 'HEURE') THEN
COGS Update 16.09.87
COGS     C = 1
COGS     CALL DATIME(C,DATE,X,X,X,X,X,X,HEURE,X)
COGS     WRITE (BUFFER,'(14A1)') HEURE
COGS     KINFO = BUFFER
      CALL CMSCMD('QUERY TIME (STACK LIFO',IRC,NSTACK)
      READ(*,'(A)') BUFFER
      READ(*,'(A)') BUFFER
      KINFO=BUFFER(9:15)
COGS End update
C
C NOM DE L'UTILISATEUR
      ELSE IF (MOTCLE .EQ. 'UTILISATEUR') THEN
         WRITE (BUFFER,'(6A4)') NOMCRE
         KINFO = BUFFER
C
C BASE DES PROCEDURES
      ELSE IF (MOTCLE .EQ. 'PROC') THEN
         KINFO = 'PROCAT'
C
C NOM DU FICHIER POBA
      ELSE IF (MOTCLE .EQ. 'POBA') THEN
         KINFO = 'POBA_DIRECT'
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
         IF(MOTCLE.EQ.'SYMD ')THEN
           IF(LMS+5.LE.LEN(KINFO)) KINFO(LMS+1:)='symd.d'
         ELSE
           IF(LMS+5.LE.LEN(KINFO)) KINFO(LMS+1:)='.help'
         ENDIF

C 
C PREFIXE DU CATALOGUE TESD (DATA DE TEST)
      ELSE IF (MOTCLE .EQ. 'TESD' ) THEN
         KINFO = ' ' 
C
C ERREUR
      ELSE
         WRITE (IINFO('I'),*) 'KINFO : MOT-CLE INCONNU : ', MOTCLE
         KINFO = ' '
      END IF
      END
