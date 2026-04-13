      SUBROUTINE TRONOE(M,NOE1,NOE2,N11,N12,NDSD1,N21,N22,NDSD2,
     +                  NREF1,NREF2,MDIFF,IAPOIN,NPOINI)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INITIALISATION DES DONNEES POUR LA CREATION D'UN QUADRANGLE.
C ---   RECHERCHE DES NOUVEAUX NUMEROS DES POINTS NOE1 ET NOE2 AINSI
C       QUE LEUR NUMERO DE REFERENCE.
C
C          NOE1                     N11----N21       ( NREF1 )
C           |                        |      |
C           |                        |      |
C     NDSD1 | NDSD2     --->   NDSD1 |      | NDSD2
C           |                        |      |
C           |                        |      |
C          NOE2                     N12----N22       ( NREF2 )
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C   M       : SUPER-TABLEAU.
C   NOE1    : ORIGINE DE L'ARETE.
C   NOE2    : EXTREMITE DE L'ARETE.
C   NDSD1,NDSD2 : NUMEROS DE DEUX SOUS-DOMAINES AYANT CETTE ARETE.
C   IAPOIN  : ADRESSE DANS M DU TABLEAU DES POINTS SUR LES INTERFACES.
C   NPOINI  : NOMBRE DE QUADRUPLETS DANS LE TABLEAU POINTE PAR IAPOIN.
C PARAMETRES DE SORTIE :
C --------------------
C   N11,N12 : NUMEROS DES ORIGINE ET EXTREMITE DE L'ARETE DANS LE
C             SOUS-DOMAINE DE NUMERO NDSD1.
C   N21,N22 : NUMEROS DES ORIGINE ET EXTREMITE DE L'ARETE DANS LE
C             SOUS-DOMAINE DE NUMERO NDSD2.
C   NREF1   : NUMERO DE REFERENCE DES POINTS N11 ET N21
C   NREF2   : NUMERO DE REFERENCE DES POINTS N12 ET N22
C   MDIFF   = MDIFF ( N11 , N12 , N21 , N22 )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. BOURGEOIS   UNIVERSITE DE NEUCHATEL   MARS 1987
C ......................................................................
      INTEGER M(*),NOE1,NOE2,N11,N12,NDSD1,N21,N22,NDSD2,NREF1,NREF2
      INTEGER MAXDIF,MDIFF,IAPOIN,NPOINI
C
      DO 10 I=0,NPOINI-1
        IF (( NOE1 .EQ. M(IAPOIN+4*I) ) .AND.
     +      ( NDSD1 .EQ. M(IAPOIN+4*I+2) )) THEN
          N11=M(IAPOIN+4*I+1)
          NREF1=M(IAPOIN+4*I+3)
        END IF
        IF (( NOE1 .EQ. M(IAPOIN+4*I) ) .AND.
     +      ( NDSD2 .EQ. M(IAPOIN+4*I+2) )) THEN
          N21=M(IAPOIN+4*I+1)
          NREF1=M(IAPOIN+4*I+3)
        END IF
        IF (( NOE2 .EQ. M(IAPOIN+4*I) ) .AND.
     +      ( NDSD1 .EQ. M(IAPOIN+4*I+2) )) THEN
          N12=M(IAPOIN+4*I+1)
          NREF2=M(IAPOIN+4*I+3)
        END IF
        IF (( NOE2 .EQ. M(IAPOIN+4*I) ) .AND.
     +      ( NDSD2 .EQ. M(IAPOIN+4*I+2) )) THEN
          N22=M(IAPOIN+4*I+1)
          NREF2=M(IAPOIN+4*I+3)
        END IF
   10 CONTINUE
      MDIFF=MAXDIF(N11,N12,N21,N22)
C
      END
