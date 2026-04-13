      LOGICAL FUNCTION MEMBRE(M,IATAB,NUM,NVAL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FONCTION RETOURNANT .TRUE. SI LA VALEUR NUM EST DANS LE TABLEAU
C ---   POINTE PAR IATAB ET .FALSE.  SINON.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C   M     : SUPER-TABLEAU.
C   IATAB : ADRESSE DANS M DU TABLEAU DE RECHERCHE CONSIDERE.
C   NUM   : VALEUR ENTIERE CHERCHEE.
C   NVAL  : NOMBRE DE VALEURS DANS LE TABLEAU DE RECHERCHE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. BOURGEOIS   UNIVERSITE DE NEUCHATEL   MARS 1987
C ......................................................................
      INTEGER M(*),IATAB,NUM,NVAL
C
      MEMBRE=.FALSE.
      DO 10 I=0,NVAL-1
        IF ( M(IATAB+I) .EQ. NUM ) THEN
          MEMBRE=.TRUE.
        END IF
   10 CONTINUE
C
      END
