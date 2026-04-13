      INTEGER FUNCTION ARETFA(ARETE,FACE,NCGE)
C **********************************************************************
C
C  BUT:
C    RETOURNER LE NUMERO DANS UN ELEMENT 3D DE L'ARETE-IEME ARETE DE SA
C  FACE-IEME FACE.
C
C  ENTREE:
C    ARETE = NUMERO DE L'ARETE DANS LA FACE.
C    FACE  = NUMERO DE LA FACE DANS L'ELEMENT 3D.
C    NCGE  = NUMERO DE CODE GEOMETRIQUE D'UN ELEMENT 3D (5 A 7).
C
C  SORTIE:
C    ARETFA = + OU - LE NUMERO DANS L'ELEMENT DE L'ARETE DESIGNEE.
C         .GT. 0 : ARETES DE LA FACE ET DE L'ELEMENT DE MEME SENS.
C         .LT. 0 : .................................... SENS CONTRAIRES.
C
C **********************************************************************
C
C  PROGRAMMEURS: M. AUBOURG - E. MAROUBY - I.R.C.O.M. LIMOGES
C                TEL: 55 45 73 51 - JUIN 1987
C
C **********************************************************************
C
      INTEGER ARETE,FACE,NCGE
C
      INTEGER IINFO
C
      INTEGER FRANC
      PARAMETER (FRANC=0)
C
      INTEGER ARET3D(4,6,5:7)
C
      INTEGER IMPRIM
C
      DATA ARET3D / -3,-2,-1,0, 4,-6,3,0,   1,5,-4,0,   2,6,-5,0,  8*0,
     +              -3,-2,-1,0, 4,-9,-6,3,  1,5,-7,-4,  7,8,9,0,
     +                                      2,6,-8,-5,  4*0,
     +              -4,3,-2,-1, 5,-12,-8,4, 1,6,-9,-5,  9,10,11,12,
     +                                      2,7,-10,-6, 3,8,-11,-7     /
C
      IF ( 5 .LE. NCGE .AND. NCGE .LE. 7 ) THEN
        ARETFA = ARET3D(ARETE,FACE,NCGE)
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
10001 FORMAT(' *** ERREUR ARETFA: CODE',I3,' NON PREVU ***')
C
20001 FORMAT(' *** ERROR ARETFA: CODE',I3,' UNKNOWN ***')
      END
