      SUBROUTINE DOTCOD(NCOD,A,LACT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TESTE SI UN CODE EXISTE DEJA OU NON
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRE D ENTREE :
C  -------------------
C  NCOD    : CODE TESTE
C  A(LACT) : TABLEAU DEJA CODES DES PRIS EN COMPTE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DANIELE LEROY IRIA 954 90 20
C  ...................................................................
      INTEGER A
      DIMENSION A(*)
C
      IF(LACT.EQ.0) GO TO 12
      DO 10 I=1,LACT
         IF(NCOD.EQ.A(I) ) GO TO 11
   10 CONTINUE
      LACT=LACT+1
      A(LACT)=NCOD
   11 RETURN
   12 LACT=1
      A(LACT)=NCOD
      END
