      CHARACTER*1 FUNCTION NUMALP(NB)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER, A PARTIR DE L'ENTIER NB, UN CARACTERE SELON LA REGLE :
C            -1  DONNE  '%'
C      0 ...  9  DONNE  '0' ... '9'  (CODE ASCII 48-57)
C     10 ... 35  DONNE  'A' ... 'Z'  (CODE ASCII 65-90)
C     36 ... 56  DONNE   CODES ASCII NON UTILISES<90
C     57 ... 222 DONNE   CODES ASCII NON >90
C     TOUTE AUTRE VALEUR DONNE '*'
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION IDIR(21)
      DATA IDIR /32,33,34,35,36,38,39,40,41,43,44,45,46,47,58,59,60,
     &           61,62,63,64/
C    
      IF ( 0 .LE. NB .AND. NB .LE.9) THEN
         NUMALP = CHAR(48+NB)
      ELSE IF (10 .LE. NB .AND. NB .LE. 35) THEN
         NUMALP = CHAR(55+NB)
      ELSE IF (36 .LE. NB .AND. NB .LE. 56) THEN
         NUMALP = CHAR(IDIR(NB-35))
      ELSE IF (57 .LE. NB .AND. NB .LE.222 ) THEN
         NUMALP = CHAR(NB+34)
      ELSE IF (-1.EQ.NB) THEN
         NUMALP = '%'
      ELSE
         NUMALP = '*'
      END IF
      END
