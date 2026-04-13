      SUBROUTINE ECRCAL (NOMT,TABLE,L)
C
C***********************************************************************
C     BUT : IMPRESSION DU CONTENU DU TABLEAU ENTIER D'UN COMMUN DE S.D.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUIN 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*4  CHAR2*2,CHAR4,NOMT,TXT
      INTEGER      TABLE(L)
C
      CHAR2(1:2) = NOMT(1:2)
      IF (CHAR2.EQ.'AM')  THEN
         TXT = 'AMAT'
      ELSE IF (CHAR2.EQ.'B ')  THEN
         TXT = 'B   '
      ELSE IF (CHAR2.EQ.'BD')  THEN
         TXT = 'BDCL'
      ELSE IF (CHAR2.EQ.'CO')  THEN
         TXT = 'COOR'
      ELSE IF (CHAR2.EQ.'CT')  THEN
         TXT = 'CTFR'
      ELSE IF (CHAR2.EQ.'MA')  THEN
         TXT = 'MAIL'
      ELSE IF (CHAR2.EQ.'MG')  THEN
         TXT = 'MGRI'
      ELSE IF (CHAR2.EQ.'MU')  THEN
         TXT = 'MUA '
      ELSE IF (CHAR2.EQ.'NO')  THEN
         TXT = 'NOPO'
      ELSE IF (CHAR2.EQ.'TA')  THEN
         TXT = 'TAE '
      END IF
C
      IMPRIM=IINFO ('I')
      WRITE (IMPRIM,'(10X,''IMPRESSION DU TABLEAU D''''IDENTIFICATEUR ''
     .,A,'',''/10X,''CONTENU DU COMMUN D''''UNE S.D. '',A/)')
     .       NOMT,TXT
C
      WRITE (IMPRIM,'(5X,''INDICATEUR D''''ENREGISTREMENT :'',I10)')
     .               TABLE(1)
C
      NBTAB = (L-1)/3
      INDIC = 1
      DO 1 I=1,NBTAB
      TXT   = CHAR4 (TABLE(INDIC+1))
      IATAB = TABLE(INDIC+2)
      LTAB  = TABLE(INDIC+3)
      INDIC = INDIC+3
      WRITE (IMPRIM,'(5X,''TABLEAU : '',A,''  POINTEUR : '',I10,''  LONG
     .UEUR : '',I10)')  TXT,IATAB,LTAB
    1 CONTINUE
C
      WRITE (IMPRIM,'(15X,''NOMBRE DE VARIABLES IMPRIMEES : '',I10)')  L
C
      END
