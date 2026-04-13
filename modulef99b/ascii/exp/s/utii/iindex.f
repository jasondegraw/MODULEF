      INTEGER FUNCTION IINDEX(M,NNUM,IATAB,NUM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FONCTION RETOURNANT LA POSITION DE LA VALEUR NUM DANS LE TABLEAU
C ---   DE M POINTE PAR IATAB OU 0 SI CETTE VALEUR NE S'Y TROUVE PAS.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C   M     : SUPER-TABLEAU.
C   NNUM  : NOMBRE DE VALEURS DANS LE TABLEAU DE RECHERCHE.
C   IATAB : ADRESSE DANS M DU TABLEAU DE RECHERCHE CONSIDERE.
C   NUM   : VALEUR ENTIERE CHERCHEE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. BOURGEOIS   UNIVERSITE DE NEUCHATEL   MARS 1987
C ......................................................................
      INTEGER M(*),NNUM,IATAB,NUM
C
      IINDEX=0
      DO 10 I=1,NNUM
        IF ( M(IATAB+I-1) .EQ. NUM ) THEN
          IINDEX=I
        END IF
   10 CONTINUE
C
      END
