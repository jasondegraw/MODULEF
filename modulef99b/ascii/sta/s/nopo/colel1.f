      SUBROUTINE COLEL1(TABGRO,NP,ARETG,CODE1,CODE2,NA,NES,XYZG,
     +                  TABELG,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : ( DU S.P.  COLELS DE COLIB2, VOIR COLELS )
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --
C         NP     : NOMBRE DE SOMMETS GROSSIERS
C         NA     : NOMBRE D'ARETES DONNEES
C         ARETG  : LE TABLEAU GENERAL DES ARETES
C         CODE1  : CODAGE DES ARETES : RANG
C         CODE2  : CODAGE DES ARETES : VALEUR
C         NES    : NOMBRE D'ELEMENTS GROSSIERS A CREER
C         TABGRO : LES ELEMENTS GROSSIERS DONNEES
C         XYZG(3,*) : COORDONNEES DES SOMMETS ( TABLEAU GENERAL )
C     OUT :
C     --- TABELG : TABLEAU GENERAL DES ELEMENTS GROSSIERS A DECOUPER
C            TABELG(I,1)     : NCGE ELEMENT
C            TABELG(I,2)     : NCGE SOUS-ELEMENTS
C            TABELG(I,3)     : SOUS-DOMAINE
C            TABELG(I,4:11)  : LES SOMMETS
C         XYZG(3,*) : LES COORDONNEES FINALES
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .................................................................
      INTEGER NCGE,DECOUP,CODEA,ISOMD(8),IAUX(8)
      INTEGER TABGRO(11),ARETG(NA,*)
      INTEGER TABELG(NES,*)
      INTEGER CODE1(NA),CODE2(NA),IDEC(12)
      INTEGER NARTRI(6),NARQUA(8)
      REAL    XYZG(3,*)
      COMMON / COLDEB / NPGROS,NPARET,NPFACE,NPINT
C
      DATA NARTRI / 1,2, 2,3, 3,1 /
      DATA NARQUA / 1,2, 2,3, 3,4, 4,1 /
C
  100 FORMAT(/' ****************************************************'/
     +        ' ** COLEL1 : L'' ELEMENT GROSSIER **'/
     +        ' ****************************************************'/)
  101 FORMAT(' *   NE   *  PROV *   INV   *  TYPE  *  DECOUPE  ',
     +       '*  NDSD  *  SOMMETS ')
  103 FORMAT(6I9,1X,4(I6)/55X,4(I6))
  102 FORMAT(' %% COLELS : ELEMENT ',I6,' DE CODE ',I6,
     +       ' A DECOUPER EN ELEMENTS DE CODE ',I6/
     +       ' %% COLELS : CAS NON PROGRAMME DANS CETTE VERSION')
  200 FORMAT(' %% COLELS : LE NOMBRE DE POINTS DES ARETES DE L''ELEMENT'
     +       ,I6/' : ',3(I6),' EST INCOMPATIBLE ')
C
      IMPRIM = IINFO('IMPRIMANTE')
C
      NPGROS = NP
C
      INTER = 1
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,100)
         WRITE (IMPRIM,101)
      END IF
C
      IEL = 0
         I = 1
         NCGE   = TABGRO(1)
         NBSOM  = NBSOME(NCGE)
         DECOUP = TABGRO(10)
         NDSD   = TABGRO(11)
C
         DO 2 J=1,NBSOM
            ISOMD(J) = TABGRO(1+J)
            IAUX(J)  = ISOMD(J)
    2    CONTINUE
C        ----------------------------------------------------
C        ------   CONTROLE DE L'ORIENTATION            ------
C        ----------------------------------------------------
         INV = 0
         CALL SIGVOL(NCGE,ISOMD,XYZG,INV)
         IF ( INV .EQ. 1 ) THEN
            IF ( NCGE .EQ. 3 ) THEN
               IAUX(2) = ISOMD(3)
               IAUX(3) = ISOMD(2)
            ELSE IF ( NCGE .EQ. 4 ) THEN
               IAUX(2) = ISOMD(4)
               IAUX(4) = ISOMD(2)
            END IF
         END IF
         DO 3 J=1,NBSOM
            ISOMD(J) = IAUX(J)
    3    CONTINUE
C        ----------------------------------------------------
C        ------   COHERENCE DE LA DECOUPE DES ARETES   ------
C        ------   POUR CHAQUE ELEMENT                  ------
C        ----------------------------------------------------
         ICOUP = 0
         NBAR  = NBARET(NCGE)
         NP1 = NP + 1
         IF ( NCGE .EQ. 3 ) THEN
            DO 30 J=1,NBAR
               J1    = NARTRI(2*J-1)
               J2    = NARTRI(2*J  )
               IEX1  = ISOMD(J1)
               IEX2  = ISOMD(J2)
               CODEA = MIN(IEX1,IEX2) * NP1 + MAX(IEX1,IEX2)
               CALL RECCOD(CODE1,CODE2,NA,CODEA,KAR)
               IDEC(J) = ARETG(KAR,4)
   30       CONTINUE
            NBRE = IDEC(1)
            DO 31 J=2,NBAR
               IF ( IDEC(J) .NE. NBRE ) ICOUP = 1
   31       CONTINUE
         ELSE IF ( NCGE .EQ. 4 ) THEN
            DO 32 J=1,NBAR
               J1    = NARQUA(2*J-1)
               J2    = NARQUA(2*J  )
               IEX1  = ISOMD(J1)
               IEX2  = ISOMD(J2)
               CODEA = MIN(IEX1,IEX2) * NP1 + MAX(IEX1,IEX2)
               CALL RECCOD(CODE1,CODE2,NA,CODEA,KAR)
               IDEC(J) = ARETG(KAR,4)
   32       CONTINUE
            NBRE1 = IDEC(1)
            NBRE2 = IDEC(2)
            IF ( IDEC(3) .NE. NBRE1 ) ICOUP = 1
            IF ( IDEC(4) .NE. NBRE2 ) ICOUP = 1
         END IF
         IF ( ICOUP .NE. 0 ) THEN
            WRITE (IMPRIM,200) I,(IDEC(J),J=1,NBAR)
            CALL TILT
         END IF
C        ----------------------------------------------------
C        ------   DIVISION DUE A LA DECOUPE ( TYPE )   ------
C        ----------------------------------------------------
         ICOUP = 0
         NBEL  = 1
         ICRE  = 0
         IF ( NCGE .NE. DECOUP ) THEN
            WRITE (IMPRIM,102) I,NCGE,DECOUP
            CALL TILT
         END IF
C        ------   CREATION D'UN PREMIER DECOUPAGE      ------
    5   CONTINUE
C
         ICRE = ICRE + 1
         IEL  = IEL + 1
C
         TABELG(IEL,1) = NCGE
         TABELG(IEL,2) = DECOUP
         TABELG(IEL,3) = NDSD
         DO 6 J=1,NBSOM
            TABELG(IEL,3+J) = ISOMD(J)
    6    CONTINUE
C
         IF ( IMPRE .LT. 0 ) THEN
            WRITE (IMPRIM,103) IEL,I,INV,(TABELG(IEL,J),J=1,NBSOM+3)
         END IF
         IF ( ICOUP .EQ. 1 ) THEN
            IF ( ICRE .EQ. NBEL ) GO TO 10
            GO TO 5
         END IF
   10 CONTINUE
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,101)
      END IF
      END
