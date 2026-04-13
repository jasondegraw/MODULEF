      REAL FUNCTION RINFO(MOTCLE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     RETOURNER UNE INFORMATION DE TYPE REAL
C     *** VERSION HP-UX ***
C
C PARAMETRE D'ENTREE :
C     MOTCLE  : NATURE DE L'INFORMATION A RETOURNER, EN CLAIR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : MICHEL AUBOURG : LCOM LA356 LIMOGES
C ......................................................................
      CHARACTER*(*) MOTCLE
      INTEGER PET,GRA,PRE
      EQUIVALENCE (PETIT,PET),(GRAND,GRA),(PRECIS,PRE)
      DATA PET/Z'00800000'/
      DATA GRA/Z'7F7FFFFF'/
      DATA PRE/Z'34000000'/
C
C PLUS PETIT REEL POSITIF
      IF (MOTCLE .EQ. 'PETIT') THEN
         RINFO = PETIT
C
C PLUS GRAND REEL
      ELSE IF (MOTCLE .EQ. 'GRAND') THEN
         RINFO = GRAND
C
C PRECISION = PLUS PETIT NOMBRE P TEL QUE 1+P > 1 EN SIMPLE PRECISION
C SUR MULTICS, LA MANTISSE CONTIENT 27 BITS EN S.P., ET P = 2**-27
      ELSE IF (MOTCLE .EQ. 'PRECISION') THEN
         RINFO = PRECIS
C
C ERREUR
      ELSE
         L = IINFO('I')
         WRITE (L,*) 'RINFO : MOT-CLE INCONNU : ', MOTCLE
         RINFO = 0.
      END IF
      END
