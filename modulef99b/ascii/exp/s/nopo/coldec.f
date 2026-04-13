      SUBROUTINE COLDEC(TABELG,NDIMES,NBGRO,FAVO,ARFA,REFP,NP,ARETG,
     +                  NA,TABFAG,NF,NUMERO,MATR,XYZG,NOP2,NCGEL,
     +                  ELEM,NE,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TRAITER LES SUPER ELEMENTS DONNES  ( S.P. DE COLIB2 1989 )
C     ---   DECOUPAGE EN SOUS ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  TABELG : TABLEAU GENERAL DES ELEMENTS GROSSIERS A DECOUPER
C         NBGRO  : NOMBRE D'ELEMENTS GROSSIERS DONNES
C         FAVO,ARFA : POINTEURS VOL->FACES ET FACES->ARETES
C         REFP   : REFERENCE DES POINTS GROSSIERS
C         NP     : NOMBRE DE SOMMETS GROSSIERS
C         ARETG  : TABLEAU GENERAL DES ARETES
C         NA     : NOMBRE D'ARETES DONNEES
C         TABFAG : TABLEAU DES FACES GROSSIERES
C         NF     : NOMBRE DE FACES
C         NUMERO : PREMIER NUMERO LIBRE POUR LES NOEUDS
C         XYZG(3,*) : COORDONNEES ( TABLEAU GENERAL )
C         MATR   : TABLEAU AUXILIAIRE
C     OUT :
C     --- ELEM(36,*) : DESCRIPTION DES ELEMENTS FINIS
C         XYZG(3,*) : LES COORDONNEES FINALES ( COMPLEMENT )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .................................................................
      INTEGER TABELG(NE,*),ARETG(NA,*),REFP(*),TABFAG(NF,*),MATR(*)
      INTEGER FAVO(6,*),ARFA(4,*),NOP2(27)
      INTEGER POVF(6),POFA(6,4),TABSUP(11)
      INTEGER ELEM(36,*),NCGEL(*)
      REAL    XYZG(3,*)
  100 FORMAT(/' ** COLDEC : DECOUPE DE L''ELEMENT ',I6,' EN ',I6,
     +        ' SOUS ELEMENTS ** '/)
C
      IMPRIM = IINFO('IMPRIMANTE')
C     -------- --------------------------------------------------------
C     ------          BOUCLE SUR LES ELEMENTS GROSSIERS          ------
C     -----------------------------------------------------------------
      NE   = 0
      NDSD = 0
      NNR  = 0
      DO 1 I=1,27
         NOP2(I) = 0
    1 CONTINUE
      DO 10 IEL=1,NBGRO
         DO 2 J=1,11
            TABSUP(J) = TABELG(IEL,J)
    2    CONTINUE
         DO 4 J=1,6
            POVF(J) = FAVO(J,IEL)
            DO 3 K=1,4
               POFA(J,K) = ARFA(K,POVF(J))
    3       CONTINUE
    4    CONTINUE
         NEOLD = NE
         CALL COLDE1(NDIMES,TABSUP,IEL,POVF,TABFAG,NF,POFA,ARETG,NA,
     +               NUMERO,XYZG,REFP,MATR,NDSD,NNR,NOP2,NCGEL,ELEM,
     +               NE,IMPRE)
         IF ( IMPRE .LT. 0 ) THEN
             NEIEL = NE - NEOLD
             WRITE (IMPRIM,100) IEL,NEIEL
         END IF
   10 CONTINUE
      NOP2(2) = NNR
      NOP2(3) = NDSD
      END
