      INTEGER FUNCTION TRCSOM(S,AF,NCGE)
C **********************************************************************
C
C  BUT:
C    REOURNER LE NUMERO LOCAL DANS L'ELEMENT DE CODE NCGE DU S-IEME
C  SOMMET DE SA AF-IEME ARETE OU FACE.
C
C  ENTREE:
C    S    = NUMERO DU SOMMET SUR L'ARETE (ELEMENT 2D).
C         = .................... LA FACE (....... 3D).
C    AF   = NUMERO DE L'ARETE DANS L'ELEMENT (ELEMENT 2D).
C         = ......... LA FACE .............. (....... 3D).
C    NCGE = NUMERO DE CODE GEOMETRIQUE DE L'ELEMENT (3 A 7).
C
C  SORTIE:
C    TRCSOM = NUMERO DANS L'ELEMENT DU SOMMET AINSI DESIGNE.
C
C **********************************************************************
C
C  PROGRAMMEURS: M. AUBOURG - E. MAROUBY - I.R.C.O.M. LIMOGES
C                TEL: 55 45 73 51 - JUIN 1987
C
C **********************************************************************
C
      INTEGER S,AF,NCGE
C
      INTEGER IINFO
C
      INTEGER FRANC
      PARAMETER (FRANC=0)
C
      INTEGER POIN2D(2,4,3:4),POIN3D(4,6,5:7)
C
      INTEGER IMPRIM
C
      DATA POIN2D / 1,2, 2,3, 3,1, 0,0, 1,2, 2,3, 3,4, 4,1 /
      DATA POIN3D / 1,3,2,0, 1,4,3,0, 1,2,4,0, 2,3,4,0, 8*0,
     +              1,3,2,0, 1,4,6,3, 1,2,5,4, 4,5,6,0, 2,3,6,5, 4*0,
     +              1,4,3,2, 1,5,8,4, 1,2,6,5, 5,6,7,8, 2,3,7,6,
     +                                                        3,4,8,7 /
C
      IF ( 3 .LE. NCGE .AND. NCGE .LE. 4 ) THEN
        TRCSOM = POIN2D(S,AF,NCGE)
      ELSE IF (5 .LE. NCGE .AND. NCGE .LE. 7 ) THEN
        TRCSOM = POIN3D(S,AF,NCGE)
      ELSE
        IMPRIM = IINFO('IMPRIMANTE')
        IF ( IINFO('LANGUE') .EQ. FRANC ) THEN
          WRITE (IMPRIM,10001) NCGE
        ELSE
          WRITE (IMPRIM,20001) NCGE
        END IF
        CALL ARRET(88)
      END IF
C
      RETURN
10001 FORMAT(' *** ERREUR TRCSOM: CODE',I3,' NON PREVU ***')
C
20001 FORMAT(' *** ERROR TRCSOM: CODE',I3,' UNKNOWN ***')
      END
