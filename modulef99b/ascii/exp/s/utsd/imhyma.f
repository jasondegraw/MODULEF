      SUBROUTINE IMHYMA(M,NFHYMA,NIHYMA,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMRESSION DES TABLEAUX DE LA SD HYMA , CROISSANTE AVEC IMPR
C  ---    FICHIER NFHYMA ( OU MC SI 0 ) , NIVEAU NIHYMA
C  ...................................................................
      DIMENSION M(*),NZHYMA(13)
      COMMON/ALHYMA/NEHYMA,NHYM0,IAHYM0,LHYM0,NHYM1,IAHYM1,LHYM1,
     +                     NHYM2,IAHYM2,LHYM2,NHYM3,IAHYM3,LHYM3
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IMPLEC,INILEC,FILLER
      EQUIVALENCE (NEHYMA,NZHYMA(1))
  100 FORMAT(/' TABLEAU H Y M 2   '/1X,16('-')/
     + ' DIMENSION DE LA MATRICE DES ADRESSES       (NHYP) : ',I6/
     + ' TAILLE D UNE SOUS-MATRICE                  (NSMA) : ',I6/
     + ' TYPE DES SOUS-MATRICES                     (NSTT) : ',I6,1X,2A4
     +/' NOMBRE DE NOEUDS                            (NOE) : ',I6/
     + ' NOMBRE DE MOTS D''UNE SOUS-MATRICE         (LPAGE) : ',I6/
     + ' NOMBRE DE SOUS-MATRICES                  (NBPAGE) : ',I6/
     + ' NOMBRE CONSTANT DE D.L. PAR NOEUD (0 SINON)  (ND) : ',I6/
     + ' CODE DE STOCKAGE DE LA MATRICE           (NCODST) : ',I6/
     + ' NOMBRE DE MOTS DE LA MATRICE DES ADRESSES (LHYM3) : ',I6/
     + ' ORDRE DES MATRICES                         (NTDL) : ',I6)
  101 FORMAT(/' TABLE H Y M 2   '/1X,14('-')/
     + ' SIZE OF THE MATRIX OF THE ADDRESSES        (NHYP) : ',I6/
     + ' SIZE OF A SUB-MATRIX                       (NSMA) : ',I6/
     + ' TYPE OF THE SUB-MATRICES                   (NSTT) : ',I6,1X,2A4
     +/' NUMBER OF NODES                             (NOE) : ',I6/
     + ' NUMBER OF WORDS OF A SUB-MATRIX           (LPAGE) : ',I6/
     + ' NUMBER OF SUB-MATRICES                   (NBPAGE) : ',I6/
     + ' CONSTANT NUMBER OF D.O.F. BY NODE (0 IF NOT) (ND) : ',I6/
     + ' STORAGE OPTION OF THE MATRIX             (NCODST) : ',I6/
     + ' NUMBER OF WORDS OF THE MATRIX OF ADDRESSES(LHYM3) : ',I6/
     + ' RANK OF THE MATRICES                       (NTDL) : ',I6)
  110 FORMAT(' LA MATRICE N''EXISTE PAS                  (IEHYMA) : ',I6
     +)
  111 FORMAT(' THE MATRIX DOES NOT EXIST                (IEHYMA) : ',I6)
  120 FORMAT(' LA MATRICE EXISTE                        (IEHYMA) : ',I6)
  121 FORMAT(' THE MATRIX EXISTS                        (IEHYMA) : ',I6)
  200 FORMAT(/' TABLEAU H Y M 3 '/1X,16('-')/
     +'  MATRICE DES ADRESSES DE A'/1X,12('-')/)
  201 FORMAT(/' TABLE H Y M 3 '/1X,14('-')/
     +'  MATRIX OF THE ADDRESSES OF A'/1X,12('-')/)
  300 FORMAT(/' PAGE',I8/)
C
      IF(IMPR.LE.0) RETURN
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      CALL SDREST(M,'HYMA',NFHYMA,NIHYMA,NZHYMA,13,NCHYMA,ICHYMA)
C     ---   IMPRESSION DES 2 PREMIERS TABLEAUX   ---
      IF (IMPR .GE. 2) CALL  IMTA01(M,M(IAHYM0),M(IAHYM1),IMPR)
      NSTT = M(IAHYM2+2)
      CALL TYPCLA(NSTT,NM1,NM2)
C     ---   TABLEAU HYM2   ---
      IEHYMA = M( IAHYM2 + 10 )
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,101) (M(IAHYM2-1+I),I=1,2),M(IAHYM2+2),NM1,NM2,
     +                      (M(IAHYM2+I),I=3,9)
         IF ( IEHYMA .EQ. 0 ) WRITE (IMPRIM,111) IEHYMA
         IF ( IEHYMA .EQ. 1 ) WRITE (IMPRIM,121) IEHYMA
      ELSE
         WRITE (IMPRIM,100) (M(IAHYM2-1+I),I=1,2),M(IAHYM2+2),NM1,NM2,
     +                      (M(IAHYM2+I),I=3,9)
         IF ( IEHYMA .EQ. 0 ) WRITE (IMPRIM,110) IEHYMA
         IF ( IEHYMA .EQ. 1 ) WRITE (IMPRIM,120) IEHYMA
      END IF
C     ---   TABLEAU HYM3   ---
      IF (IMPR .LT. 3) RETURN
      IF ( ILANG.EQ.1 ) THEN
         WRITE (IMPRIM,201)
      ELSE
         WRITE (IMPRIM,200)
      END IF
      NBPAGE = M(IAHYM2+5)
      LE = M(IAHYM2 + 8)
      CALL IMPRIA('HYM3',1,1,LE,M(IAHYM3),M(IAHYM3),M(IAHYM3),M(IAHYM3))
      IF ( IMPR .LE. 4  .OR.  IEHYMA .EQ. 0 ) RETURN
C     ---    TABLEAU HYM4   ---
      LE     = M(IAHYM2+4)
      NFHYMB = -NFHYMA
      LPAGE = M(IAHYM2+4)
      IAHYM = 0
      CALL READRE(NSTT,':HYM',IAHYM,LPAGE,M,NUMC)
      IF ( NSTT .EQ. 5 ) LE = LE / 2
      IF ( IMPR .LT. 9 ) THEN
         LE     = MIN(100,LE)
         NBPAGE = MIN(5,NBPAGE)
      ENDIF
      DO 4 I=1,NBPAGE
         NEHYMA = NEHYMA+1
         CALL LECDIR(NFHYMB,NEHYMA,M(IAHYM))
         WRITE (IMPRIM,300) I
      CALL IMPRIA('    ',NSTT,1,LE,M(IAHYM),M(IAHYM),M(IAHYM),M(IAHYM))
    4 CONTINUE
      END
