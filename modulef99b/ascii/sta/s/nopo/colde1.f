      SUBROUTINE COLDE1(NDIMES,TABELG,IEL,POVF,TABFAG,NF,POFA,ARETG,NA,
     +                  NUMERO,XYZG,REFP,MATR,NDSD,NNR,NOP2,NCGEL,ELEM,
     +                  NE,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TRAITER LES SUPER ELEMENTS DONNES  ( S.P. DE COLIB2 1989 )
C     ---   DECOUPAGE EN SOUS ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  TABELG : TABLEAU DE L'ELEMENTS GROSSIER IEL A DECOUPER
C         POVF,POFA : POINTEURS VOL->FACES ET FACES->ARETES POUR IEL
C         REFP   : REFERENCE DES POINTS GROSSIERS
C         ARETG  : TABLEAU GENERAL DES ARETES
C         NA     : NOMBRE D'ARETES DONNEES
C         TABFAG : TABLEAU DES FACES GROSSIERES
C         NF     : NOMBRE DE FACES
C         NUMERO : PREMIER NUMERO LIBRE POUR LES NOEUDS
C         MATR   : TABLEAU AUXILIAIRE
C     OUT :
C     --- ELEM(36,*) : DESCRIPTION DES ELEMENTS FINIS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .................................................................
      SAVE
      PARAMETER ( LONGAR = 1224  , LONGFA = 60024 )
C     !!!!!!!!  AU PLUS 100 POINTS PAR ARETES    !!!!!!!!!!!!!!!!!!!!!!
C     !!!!!!!!        100*100     PAR FACES      !!!!!!!!!!!!!!!!!!!!!!
      INTEGER TABELG(11),ARETG(NA,*),REFP(*),TABFAG(NF,*),MATR(*)
      INTEGER NOP2(27),POVF(6),POFA(6,4),IS(8),KA(12),KF(6),NB(12,3)
      INTEGER ARETE(LONGAR),ARETX(LONGAR),FACE(LONGFA),FACEX(LONGFA)
      INTEGER ELEM(36,*),NCGEL(*)
      REAL XYZG(3,*)
C
      IMPRIM = IINFO('IMPRIMANTE')
C     -------- --------------------------------------------------------
C     ------          TRAITEMENT DE L'ELEMENT IEL                ------
C     -----------------------------------------------------------------
      NEOLD = NE
      NCGE  = TABELG(1)
      NDSD  = MAX( NDSD,TABELG(3) )
      NBSO = NBSOME(NCGE)
      NBAR = NBARET(NCGE)
      NBFA = NBFACE(NCGE)
C     ------   INITIALISATIONS    ------
      DO 1 K=1,NBSO
         IS(K) = TABELG(K+3)
         NNR   = MAX( NNR,REFP(IS(K)) )
    1 CONTINUE
      DO 2 K=1,MAX(NBAR,1)
         KA(K) = 0
    2 CONTINUE
      DO 3 K=1,NBFA
         KF(K) = 0
    3 CONTINUE
      DO 4 K=1,12
         NB(K,1) = 0
         NB(K,2) = 0
         NB(K,3) = 0
    4 CONTINUE
      IF ( NCGE .EQ. 2 ) THEN
C        -------------------------------------------------------
C        ------   CAS DU SEGMENT                          ------
C        -------------------------------------------------------
C        ------   REMPLIR ARETE(NBAR,*)                   ------
         NBAR = 1
         K    = 1
         L    = 1
         I    = ABS( POFA(K,L) )
         NREF = ARETG(I,5)
         NNR   = MAX( NNR,NREF )
         ARETX(1) = ARETG(I,1)
         ARETX(2) = ARETG(I,2)
         NPINT    = ARETG(I,4)
         DO 222 LL=1,NPINT
            ARETX(2+LL) = ARETG(I,5+LL)
  222    CONTINUE
         CALL AREPER(I,KA,IEL,NCGE,IS,NREF,ARETX(1),ARETX(3),
     +               NPINT,NB,ARETE,NBAR)
C
C        -------------------------------------------------------
C        ------   ENUMERATION DES SOUS-ELEMENTS           ------
C        -------------------------------------------------------
         NB1 = NB(1,1)
         CALL NUMSEG(TABELG,REFP,ARETE,IEL,NB1,NUMERO,MATR,
     +               XYZG,NCGEL,ELEM,NE,IMPRE)
         NSEG  = NE - NEOLD
         NOP2(5)  = NOP2(5) + NSEG
         NOP2(7)  = NOP2(7) + NSEG
         NOP2(22) = NUMERO - 1
      ELSE IF ( NCGE .EQ. 3 ) THEN
C        -------------------------------------------------------
C        ------   CAS DU TRIANGLE                         ------
C        -------------------------------------------------------
C        ------   REMPLIR ARETE(NBAR,*) ET FACE(NBFA,*)   ------
         NBFA  = 1
         KF(1) = 0
         DO 31 K=1,NBFA
            IFA   = ABS( POVF(K) )
            NREF  = TABFAG(IFA,2)
            NNR   = MAX( NNR,NREF )
            NPINT = TABFAG(IFA,3)
            DO 311 L=1,NPINT + 4
               LL = 3 + L
               FACEX( L) = TABFAG(IFA,LL)
  311       CONTINUE
            DO 312 L=1,3
               I     = ABS( POFA(K,L) )
               NB(L,1) = ARETG(I,4)
               NB(L,2) = ARETG(I,1)
               NB(L,2) = ARETG(I,2)
  312       CONTINUE
            IEX1 = 0
C           ---   REMPLIR FACE :
            CALL FACPER(K,KF,IEL,NCGE,IS,NB,NREF,FACEX(1),FACEX(5),FACE)
   31    CONTINUE
         DO 32 K=1,NBFA
C           ---   REMPLIR ARETE :
            DO 321 L=1,3
               I    = ABS( POFA(K,L) )
               NREF = ARETG(I,5)
               NNR   = MAX( NNR,NREF )
               ARETX(1) = ARETG(I,1)
               ARETX(2) = ARETG(I,2)
               NPINT    = ARETG(I,4)
               DO 322 LL=1,NPINT
                  ARETX(2+LL) = ARETG(I,5+LL)
  322          CONTINUE
               CALL AREPER(I,KA,IEL,NCGE,IS,NREF,ARETX(1),ARETX(3),
     +                     NPINT,NB,ARETE,NBAR)
  321       CONTINUE
   32    CONTINUE
C
C        -------------------------------------------------------
C        ------   ENUMERATION DES SOUS-ELEMENTS           ------
C        -------------------------------------------------------
         NB1 = NB(1,1)
         CALL NUMTRI(TABELG,REFP,ARETE,FACE,IEL,NB1,NUMERO,MATR,
     +               XYZG,NCGEL,ELEM,NE,NDIMES,IMPRE)
         NTRI = NE - NEOLD
         NOP2(5)  = NOP2(5) + NTRI
         NOP2(8)  = NOP2(8) + NTRI
         NOP2(22) = NUMERO - 1
      ELSE IF ( NCGE .EQ. 4 ) THEN
C        -------------------------------------------------------
C        ------   CAS DU QUADRANGLE                       ------
C        -------------------------------------------------------
C        ------   REMPLIR ARETE(NBAR,*) ET FACE(NBFA,*)   ------
         NBFA  = 1
         KF(1) = 0
         DO 41 K=1,NBFA
            IFA   = ABS( POVF(K) )
            NREF  = TABFAG(IFA,2)
            NNR   = MAX( NNR,NREF )
            NPINT = TABFAG(IFA,3)
            DO 411 L=1,NPINT + 4
               LL = 3 + L
               FACEX( L) = TABFAG(IFA,LL)
  411       CONTINUE
            DO 412 L=1,4
               I     = ABS( POFA(K,L) )
               NB(L,1) = ARETG(I,4)
               NB(L,2) = ARETG(I,1)
               NB(L,3) = ARETG(I,2)
  412       CONTINUE
            IEX1 = 0
C           ---   REMPLIR FACE :
            CALL FACPER(K,KF,IEL,NCGE,IS,NB,NREF,FACEX(1),FACEX(5),FACE)
   41    CONTINUE
         DO 42 K=1,NBFA
C           ---   REMPLIR ARETE :
            DO 421 L=1,4
               I    = ABS( POFA(K,L) )
               NREF = ARETG(I,5)
               NNR   = MAX( NNR,NREF )
               ARETX(1) = ARETG(I,1)
               ARETX(2) = ARETG(I,2)
               NPINT    = ARETG(I,4)
               DO 422 LL=1,NPINT
                  ARETX(2+LL) = ARETG(I,5+LL)
  422          CONTINUE
               CALL AREPER(I,KA,IEL,NCGE,IS,NREF,ARETX(1),ARETX(3),
     +                     NPINT,NB,ARETE,NBAR)
  421       CONTINUE
   42    CONTINUE
C        -------------------------------------------------------
C        ------   ENUMERATION DES SOUS-ELEMENTS           ------
C        -------------------------------------------------------
         NB1 = NB(1,1)
         NB2 = NB(2,1)
         CALL NUMQUA(TABELG,REFP,ARETE,FACE,IEL,NB1,NB2,NUMERO,
     +               MATR,XYZG,NCGEL,ELEM,NE,NDIMES,IMPRE)
         NQUA = NE - NEOLD
         NOP2(5)  = NOP2(5) + NQUA
         NOP2(9)  = NOP2(9) + NQUA
         NOP2(22) = NUMERO - 1
      ELSE IF ( NCGE .EQ. 5 ) THEN
C        -------------------------------------------------------
C        ------   CAS DU TETRAEDRE                        ------
C        -------------------------------------------------------
C        ------   REMPLIR ARETE(NBAR,*) ET FACE(NBFA,*)   ------
         DO 51 K=1,NBFA
            IFA   = ABS( POVF(K) )
            NREF  = TABFAG(IFA,2)
            NNR   = MAX( NNR,NREF )
            NPINT = TABFAG(IFA,3)
            DO 511 L=1,NPINT + 4
               LL = 3 + L
               FACEX( L) = TABFAG(IFA,LL)
  511       CONTINUE
            DO 512 L=1,3
               I     = ABS( POFA(K,L) )
               NB(L,1) = ARETG(I,4)
               NB(L,2) = ARETG(I,1)
               NB(L,3) = ARETG(I,2)
  512       CONTINUE
            IEX1 = 0
C           ---   REMPLIR FACE :
            CALL FACPER(K,KF,IEL,NCGE,IS,NB,NREF,FACEX(1),FACEX(5),FACE)
   51    CONTINUE
         DO 52 K=1,NBFA
C           ---   REMPLIR ARETE :
            DO 521 L=1,3
               I    = ABS( POFA(K,L) )
               NREF = ARETG(I,5)
               NNR   = MAX( NNR,NREF )
               ARETX(1) = ARETG(I,1)
               ARETX(2) = ARETG(I,2)
               NPINT    = ARETG(I,4)
               DO 522 LL=1,NPINT
                  ARETX(2+LL) = ARETG(I,5+LL)
  522          CONTINUE
               CALL AREPER(I,KA,IEL,NCGE,IS,NREF,ARETX(1),ARETX(3),
     +                     NPINT,NB,ARETE,NBAR)
  521       CONTINUE
   52    CONTINUE
C        -------------------------------------------------------
C        ------   ENUMERATION DES SOUS-ELEMENTS           ------
C        -------------------------------------------------------
         NB1 = NB(1,1)
         CALL NUMTET(TABELG,REFP,ARETE,FACE,IEL,NB1,NUMERO,MATR,
     +               XYZG,NCGEL,ELEM,NE,IMPRE)
         NTET = NE - NEOLD
         NOP2(5)  = NOP2(5)  + NTET
         NOP2(10) = NOP2(10) + NTET
         NOP2(22) = NUMERO - 1
      ELSE IF ( NCGE .EQ. 6  ) THEN
C        -------------------------------------------------------
C        ------   CAS DU PENTAEDRE                        ------
C        -------------------------------------------------------
C        ------   REMPLIR ARETE(NBAR,*) ET FACE(NBFA,*)   ------
         DO 61 K=1,NBFA
            IFA   = ABS( POVF(K) )
            NREF  = TABFAG(IFA,2)
            NNR   = MAX( NNR,NREF )
            NPINT = TABFAG(IFA,3)
            DO 611 L=1,NPINT + 4
               LL = 3 + L
               FACEX( L) = TABFAG(IFA,LL)
  611       CONTINUE
            NB(4,1) = 0
            DO 612 L=1,4
               I     = ABS( POFA(K,L) )
               IF ( I .EQ. 0 ) GO TO 612
               NB(L,1) = ARETG(I,4)
               NB(L,2) = ARETG(I,1)
               NB(L,3) = ARETG(I,2)
  612       CONTINUE
C           ---   REMPLIR FACE :
            CALL FACPER(K,KF,IEL,NCGE,IS,NB,NREF,FACEX(1),FACEX(5),FACE)
   61    CONTINUE
         DO 62 K=1,NBFA
C           ---   REMPLIR ARETE :
            DO 621 L=1,4
               I    = ABS( POFA(K,L) )
               IF ( I .EQ. 0 ) GO TO 621
               NREF = ARETG(I,5)
               NNR   = MAX( NNR,NREF )
               ARETX(1) = ARETG(I,1)
               ARETX(2) = ARETG(I,2)
               NPINT    = ARETG(I,4)
               DO 622 LL=1,NPINT
                  ARETX(2+LL) = ARETG(I,5+LL)
  622          CONTINUE
               CALL AREPER(I,KA,IEL,NCGE,IS,NREF,ARETX(1),ARETX(3),
     +                     NPINT,NB,ARETE,NBAR)
  621       CONTINUE
   62    CONTINUE
C        -------------------------------------------------------
C        ------   ENUMERATION DES SOUS-ELEMENTS           ------
C        -------------------------------------------------------
         NB1 = NB(1,1)
         NB2 = NB(4,1)
         CALL NUMPEN(TABELG,REFP,ARETE,FACE,IEL,NB1,NB2,NUMERO,MATR,
     +               XYZG,NCGEL,ELEM,NE,IMPRE)
         NPEN = NE - NEOLD
         NOP2(5)  = NOP2(5)  + NPEN
         NOP2(11) = NOP2(11) + NPEN
         NOP2(22) = NUMERO - 1
      ELSE IF ( NCGE .EQ. 7 ) THEN
C        -------------------------------------------------------
C        ------   CAS DE L'HEXAEDRE                       ------
C        -------------------------------------------------------
C        ------   REMPLIR ARETE(NBAR,*) ET FACE(NBFA,*)   ------
         DO 71 K=1,NBFA
            IFA   = ABS( POVF(K) )
            NREF  = TABFAG(IFA,2)
            NNR   = MAX( NNR,NREF )
            NPINT = TABFAG(IFA,3)
            DO 711 L=1,NPINT + 4
               LL = 3 + L
               FACEX( L) = TABFAG(IFA,LL)
  711       CONTINUE
            DO 712 L=1,4
               I     = ABS( POFA(K,L) )
               NB(L,1) = ARETG(I,4)
               NB(L,2) = ARETG(I,1)
               NB(L,3) = ARETG(I,2)
  712       CONTINUE
C           ---   REMPLIR FACE :
            CALL FACPER(K,KF,IEL,NCGE,IS,NB,NREF,FACEX(1),FACEX(5),FACE)
   71    CONTINUE
         DO 72 K=1,NBFA
C           ---   REMPLIR ARETE :
            DO 721 L=1,4
               I    = ABS( POFA(K,L) )
               NREF = ARETG(I,5)
               NNR   = MAX( NNR,NREF )
               ARETX(1) = ARETG(I,1)
               ARETX(2) = ARETG(I,2)
               NPINT    = ARETG(I,4)
               DO 722 LL=1,NPINT
                  ARETX(2+LL) = ARETG(I,5+LL)
  722          CONTINUE
               CALL AREPER(I,KA,IEL,NCGE,IS,NREF,ARETX(1),ARETX(3),
     +                     NPINT,NB,ARETE,NBAR)
  721       CONTINUE
   72    CONTINUE
C        -------------------------------------------------------
C        ------   ENUMERATION DES SOUS-ELEMENTS           ------
C        -------------------------------------------------------
         NB1 = NB(1,1)
         NB2 = NB(2,1)
         NB3 = NB(5,1)
         CALL NUMHEX(TABELG,REFP,ARETE,FACE,IEL,NB1,NB2,NB3,NUMERO,
     +               MATR,XYZG,NCGEL,ELEM,NE,IMPRE)
         NHEX = NE - NEOLD
         NOP2(5)  = NOP2(5)  + NHEX
         NOP2(12) = NOP2(12) + NHEX
         NOP2(22) = NUMERO - 1
      END IF
      END
