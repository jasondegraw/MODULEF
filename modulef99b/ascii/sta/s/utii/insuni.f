      SUBROUTINE INSUNI(M,IATAB,NUM,INSERE,NVAL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INSERTION DANS LE TABLEAU DE M POINTE PAR IATAB DE LA VALEUR NUM
C ---   SI CELLE-CI N'EXISTE PAS DEJA ET MISE A JOUR DE LA LONGUEUR DU
C       TABLEAU NVAL.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C --------------------
C   M      : SUPER-TABLEAU.
C   IATAB  : ADRESSE DANS M DU TABLEAU CONSIDERE POUR LA RECHERCHE.
C   NUM    : VALEUR ENTIERE A INSERER.
C   NVAL   : NOMBRE DE VALEURS DANS LE TABLEAU POINTE PAR IATAB.
C PARAMETRES DE SORTIE :
C --------------------
C   INSERE : VALEUR BOOLEENNE TELLE QUE :
C              . INSERE = .TRUE.   -->  LA VALEUR N'EXISTAIT PAS ENCORE.
C              . INSERE = .FALSE.  -->  LA VALEUR EXISTAIT DEJA.
C   NVAL   : NOMBRE DE VALEURS DANS LE TABLEAU POINTE PAR IATAB.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. BOURGEOIS   UNIVERSITE DE NEUCHATEL   MARS 1987
C ......................................................................
      INTEGER M(*),IATAB,NUM,NVAL
      LOGICAL INSERE
C
      INSERE=.TRUE.
      DO 10 I=0,NVAL-1
        IF ( M(IATAB+I) .EQ. NUM ) THEN
          INSERE=.FALSE.
        END IF
   10 CONTINUE
      IF ( INSERE ) THEN
        M(IATAB+NVAL)=NUM
        NVAL=NVAL+1
      END IF
C
      END
