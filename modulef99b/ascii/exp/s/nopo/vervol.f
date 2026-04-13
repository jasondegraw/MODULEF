      SUBROUTINE VERVOL(ELEM,IEL,NCGE,XYZG,INV)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TESTER LE VOLUME DE L'ELEMENT IEL
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 198
C     .................................................................
      INTEGER ISOMD(8)
      INTEGER ELEM(36,*)
      REAL    XYZG(3,*)
      COMMON / COLDEB / NPGROS,NPARET,NPFACE,NPINT
C
  100 FORMAT(//,' ++++++++++++++++++++++++++++++++++++++++++++++++++ '/
     +       ' %% VERVOL : ELEMENT ',I6,' CODE',I6,' DE SOMMETS ',8(I6))
  101 FORMAT('           : VOLUME NEGATIF ')
  102 FORMAT('           : VOLUME NUL , ELEMENT PLAT ')
  103 FORMAT(' %% VERVOL : ++++++   PROVENANCE DE L''ERREUR   ++++++ ')
  104 FORMAT(' %% VERVOL : ERREUR DE DONNEES SUR LES POINTS',
     +       ' GROSSIERS ')
  105 FORMAT(' %% VERVOL : ERREUR DE DONNEES SUR LES POINTS',
     +       ' INTERNES AUX ARETES GROSSIERES ')
  106 FORMAT(' %% VERVOL : ERREUR DE CALCUL SUR LES POINTS',
     +       ' INTERNES AUX FACES GROSSIERES ')
  107 FORMAT(' %% VERVOL : ERREUR DE CALCUL SUR LES POINTS',
     +       ' INTERNES AUX ELEMENTS GROSSIERS ')
  108 FORMAT('           : SI ERREUR DONNEES , REVOIR CELLES-CI '/
     +       '             LES POINTS SONT NUMEROTES DANS L''ORDRE '/
     +       '             - SOMMETS GROSSIERS ',I6,' A ',I6/
     +       '             - POINTS ARETES     ',I6,' A ',I6/
     +       '             - POINTS FACES      ',I6,' A ',I6/
     +       '             - POINTS INTERNES   ',I6,' ET PLUS'/
     +       '           : SI ERREUR CALCUL , BUG DANS LE PROGRAMME '/
     +       ' ++++++++++++++++++++++++++++++++++++++++++++++++++ '//)
  109 FORMAT( ' %% EN DIMENSION 3 , TRIANGLES ET QUADRANGLES SONT ',
     +        ' ORIENTES COMME LE BLOC DE DEPART : CE DIAGNOSTIC ',
     +        ' N''A PAS NECESSAIREMENT LE SENS D''UNE ERREUR ')
C
      IMPRIM = IINFO('IMPRIMANTE')
      NBSO   = NBSOME(NCGE)
      DO 1 I=1,NBSO
         ISOMD(I) = ELEM(I,IEL)
    1 CONTINUE
      CALL SIGVOL(NCGE,ISOMD,XYZG,INV)
      IF ( INV .NE. 0 ) THEN
         WRITE (IMPRIM,100) IEL,NCGE,(ISOMD(J),J=1,NBSO)
         IF ( INV .EQ. 1 ) THEN
            WRITE (IMPRIM,101)
         ELSE IF ( INV .EQ. - 1 ) THEN
            WRITE (IMPRIM,102)
         END IF
         WRITE (IMPRIM,103)
         INDS = 0
         INDA = 0
         INDF = 0
         INDI = 0
         DO 2 I=1,NBSO
            IS = ISOMD(I)
            IF ( IS .LE. NPGROS ) INDS = INDS + 1
            IF ( IS .GT. NPGROS .AND. IS .LE. NPARET ) INDA = INDA + 1
            IF ( IS .GT. NPARET .AND. IS .LE. NPFACE ) INDF = INDF + 1
            IF ( IS .GT. NPFACE ) INDI = INDI + 1
    2    CONTINUE
         IF ( INDS .NE. 0 ) WRITE (IMPRIM,104)
         IF ( INDA .NE. 0 ) WRITE (IMPRIM,105)
         IF ( INDF .NE. 0 ) WRITE (IMPRIM,106)
         IF ( INDI .NE. 0 ) WRITE (IMPRIM,107)
         NUM = 1
         WRITE (IMPRIM,108) NUM,NPGROS,NPGROS+1,NPARET,NPARET+1,NPFACE,
     +                      NPFACE+1
         WRITE (IMPRIM,109)
      END IF
      END
