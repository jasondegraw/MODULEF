      INTEGER FUNCTION CODEFA(FACE,NCGE)
C **********************************************************************
C
C  BUT:
C    RETOURNER LE CODE GEOMETRIQUE DE LA FACE-IEME FACE DE L'ELEMENT
C  DE CODE GEOMETRIQUE NCGE.
C
C  ENTREE:
C    FACE = NUMERO DANS L'ELEMENT (3D) DE LA FACE.
C    NCGE = NUMERO DE CODE GEOMETRIQUE D'UN ELEMENT 3D (5 A 7).
C
C  SORTIE:
C    CODEFA = NUMERO DE CODE GEOMETRIQUE DE LA FACE AINSI DESIGNEE.
C
C **********************************************************************
C
C  PROGRAMMEURS: M. AUBOURG - E. MAROUBY - I.R.C.O.M. LIMOGES
C                TEL: 55 45 73 51 - JUIN 1987
C
C **********************************************************************
C
      INTEGER FACE,NCGE
C
      INTEGER IINFO
C
      INTEGER FRANC
      PARAMETER (FRANC=0)
C
      INTEGER CODE3D(6,5:7)
C
      INTEGER IMPRIM
C
      DATA CODE3D / 3,3,3,3,0,0, 3,4,4,3,4,0, 4,4,4,4,4,4 /
C
      IF ( 5 .LE. NCGE .AND. NCGE .LE. 7 ) THEN
        CODEFA = CODE3D(FACE,NCGE)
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
10001 FORMAT(' *** ERREUR CODEFA: CODE',I3,' NON PREVU ***')
C
20001 FORMAT(' *** ERROR CODEFA: CODE',I3,' UNKNOWN ***')
      END
