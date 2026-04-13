      CHARACTER*80 FUNCTION KINFO (MOTCLE)
C ======================================================================
C
C BUT : RETOURNER UNE INFORMATION DE TYPE CHARACTER
C ----- *** VERSION VAX ***
C
C PARAMETRES D'ENTREE : MOTCLE : NATURE DE L'INFORMATION A RETOURNER,
C ---------------------          EN CLAIR
C
C AUTEUR :   SOCIETE SIMULOG
C --------   Les Quadrants
C            3, avenue du Centre
C            78182  Saint Quentin en Yvelines
C
C            tel : (1) 30.64.49.79
C
C ======================================= ( PRODUIT SIMULOG ) ==========
C
      CHARACTER*(*) MOTCLE
      CHARACTER*4   CHAR4
      CHARACTER*12  GET_USER
      CHARACTER*80  BUFFER
C
      COMMON /TRAVA1/ MTITRE (20), PADTRA (13)
C
C ----------  TABLEAUX DE CARACTERES POUR LA DATE ET L'HEURE ----------
C
      CHARACTER*1  DATI1 (9), DATF1 (6), TIMF1 (12), TIMI1 (8)
      CHARACTER*2  MONF
      CHARACTER*3  MONI
      CHARACTER*6  DATF, CENTI
      CHARACTER*8  TIMI
      CHARACTER*9  DATI
      CHARACTER*12 TIMF
C
      EQUIVALENCE  (DATI, DATI1 (1)), (DATF, DATF1 (1)),
     &             (MONI, DATI1 (4)), (MONF, DATF1 (3))
      EQUIVALENCE  (TIMF, TIMF1 (1)), (TIMI, TIMI1 (1)),
     &             (CENTI, TIMF1 (7))
C
C ----------------------------------------------------------------------
C
C 1. PARTIE PORTABLE
C ------------------
C
C TITRE
C
      IF (MOTCLE .EQ. 'TITRE') THEN
C
         WRITE (BUFFER, '(20A4)') MTITRE
         KINFO = BUFFER
C
C 2. PARTIE NON PORTABLE
C ----------------------
C
C NOM DE LA MACHINE HOTE
C
      ELSE IF (MOTCLE .EQ. 'MACHINE') THEN
C
         KINFO = 'VAX sous systeme VMS version 5.x'
C
C DATE DU JOUR (AAMMJJ)
C AA ANNEE, MM MOIS, JJ JOUR
C
      ELSE IF (MOTCLE .EQ. 'DATE') THEN
C
         CALL DATE (DATI)
         DATF1 (1) = DATI1 (8)
         DATF1 (2) = DATI1 (9)
         DATF1 (5) = DATI1 (1)
         DATF1 (6) = DATI1 (2)
C
C POUR LE MOIS, PASSAGE DU CODAGE ALPHANUM AU CODAGE NUM
C
         IF      (MONI .EQ. 'JAN') THEN
            MONF = '01'
         ELSE IF (MONI .EQ. 'FEB') THEN
            MONF = '02'
         ELSE IF (MONI .EQ. 'MAR') THEN
            MONF = '03'
         ELSE IF (MONI .EQ. 'APR') THEN
            MONF = '04'
         ELSE IF (MONI .EQ. 'MAY') THEN
            MONF = '05'
         ELSE IF (MONI .EQ. 'JUN') THEN
            MONF = '06'
         ELSE IF (MONI .EQ. 'JUL') THEN
            MONF = '07'
         ELSE IF (MONI .EQ. 'AUG') THEN
            MONF = '08'
         ELSE IF (MONI .EQ. 'SEP') THEN
            MONF = '09'
         ELSE IF (MONI .EQ. 'OCT') THEN
            MONF = '10'
         ELSE IF (MONI .EQ. 'NOV') THEN
            MONF = '11'
         ELSE IF (MONI .EQ. 'DEC') THEN
            MONF = '12'
         ENDIF
         KINFO = DATF
C
C HEURE (HHMMSSFFFFFF)
C HH HEURE DE 00 A 23, MM MINUTE DE 00 A 59, SS SECONDE DE 00 A 59,
C FFFFFF MICROSECONDE, DE 000000 A 999999
C
      ELSE IF (MOTCLE .EQ. 'HEURE') THEN
C
         CALL TIME (TIMI)
         TIMF1 (1) = TIMI1 (1)
         TIMF1 (2) = TIMI1 (2)
         TIMF1 (3) = TIMI1 (4)
         TIMF1 (4) = TIMI1 (5)
         TIMF1 (5) = TIMI1 (7)
         TIMF1 (6) = TIMI1 (8)
         CENTI     = '000000'
         KINFO     = TIMF
C
C NOM DE L'UTILISATEUR
C
      ELSE IF (MOTCLE .EQ. 'UTILISATEUR') THEN
C
         KINFO = GET_USER (1)
C
C NOM DU FICHIER POBA
C
      ELSE IF (MOTCLE .EQ. 'POBA') THEN
C
         KINFO = 'FICHIERPOBA'
C
C PREFIXE DU CATALOGUE TESD (DATA DE TEST)
      ELSE IF (MOTCLE .EQ. 'TESD' ) THEN
         KINFO = ' '
C
C SYMD
      ELSE IF (MOTCLE .EQ. 'SYMD' ) THEN
         KINFO = ' '
C
C BASE DES PROCEDURES
C
      ELSE IF (MOTCLE .EQ. 'PROC') THEN
         KINFO = 'FICHIERPROCAT'
C
C ERREUR
C
      ELSE
C
         WRITE (IINFO('I'),*) 'KINFO : MOT-CLE INCONNU : ', MOTCLE
         KINFO = ' '
C
      END IF
C
      END
