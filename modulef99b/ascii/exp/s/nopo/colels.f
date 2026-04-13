      SUBROUTINE COLELS(TABGRO,NP,NE,ARETG,CODE1,CODE2,NA,NES,XYZG,
     +                  TABELG,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TRAITER LES SUPER ELEMENTS DONNES  ( S.P. DE COLIB2 1989 )
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  NE     : NOMBRE D'ELEMENTS GROSSIERS DONNES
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
      INTEGER TABGRO(11,NE),ARETG(NA,*)
      INTEGER TABELG(NES,*)
      INTEGER CODE1(NA),CODE2(NA),IDEC(12)
      INTEGER NARTRI(6),NARQUA(8),NARTET(12),NARPEN(18),NARHEX(24)
      REAL    XYZG(3,*)
      COMMON / COLDEB / NPGROS,NPARET,NPFACE,NPINT
C
      DATA NARTRI / 1,2, 2,3, 3,1 /
      DATA NARQUA / 1,2, 2,3, 3,4, 4,1 /
      DATA NARTET / 1,2, 2,3, 3,1, 1,4, 2,4, 3,4 /
      DATA NARPEN / 1,2, 2,3, 3,1, 1,4, 2,5, 3,6, 4,5, 5,6, 6,4 /
      DATA NARHEX / 1,2, 2,3, 3,4, 4,1, 1,5, 2,6, 3,7, 4,8,
     +                                  5,6, 6,7, 7,8, 8,5 /
C
  100 FORMAT(/' ****************************************************'/
     +        ' ** COLELS : TABLEAU DES ',I6,' ELEMENTS GROSSIERS **'/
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
C      INTER = 1     OPTIM
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,100) NE
         WRITE (IMPRIM,101)
      END IF
C
      IEL = 0
      DO 10 I=1,NE
         NCGE   = TABGRO(1,I)
         NBSOM  = NBSOME(NCGE)
         DECOUP = TABGRO(10,I)
         NDSD   = TABGRO(11,I)
C
         DO 2 J=1,NBSOM
            ISOMD(J) = TABGRO(1+J,I)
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
            ELSE IF ( NCGE .EQ. 5 ) THEN
               IAUX(2) = ISOMD(3)
               IAUX(3) = ISOMD(2)
            ELSE IF ( NCGE .EQ. 6 ) THEN
               IAUX(2) = ISOMD(3)
               IAUX(3) = ISOMD(2)
               IAUX(5) = ISOMD(6)
               IAUX(6) = ISOMD(5)
            ELSE IF ( NCGE .EQ. 7 ) THEN
               IAUX(2) = ISOMD(4)
               IAUX(4) = ISOMD(2)
               IAUX(6) = ISOMD(8)
               IAUX(8) = ISOMD(6)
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
         ELSE IF ( NCGE .EQ. 5 ) THEN
            DO 33 J=1,NBAR
               J1    = NARTET(2*J-1)
               J2    = NARTET(2*J  )
               IEX1  = ISOMD(J1)
               IEX2  = ISOMD(J2)
               CODEA = MIN(IEX1,IEX2) * NP1 + MAX(IEX1,IEX2)
               CALL RECCOD(CODE1,CODE2,NA,CODEA,KAR)
               IDEC(J) = ARETG(KAR,4)
   33       CONTINUE
            NBRE = IDEC(1)
            DO 34 J=2,NBAR
               IF ( IDEC(J) .NE. NBRE ) ICOUP = 1
   34       CONTINUE
         ELSE IF ( NCGE .EQ. 6 ) THEN
            DO 35 J=1,NBAR
               J1    = NARPEN(2*J-1)
               J2    = NARPEN(2*J  )
               IEX1  = ISOMD(J1)
               IEX2  = ISOMD(J2)
               CODEA = MIN(IEX1,IEX2) * NP1 + MAX(IEX1,IEX2)
               CALL RECCOD(CODE1,CODE2,NA,CODEA,KAR)
               IDEC(J) = ARETG(KAR,4)
   35       CONTINUE
            NBRE1 = IDEC(1)
            DO 36 J=2,3
               IF ( IDEC(J) .NE. NBRE1 ) ICOUP = 1
   36       CONTINUE
            DO 37 J=7,9
               IF ( IDEC(J) .NE. NBRE1 ) ICOUP = 1
   37       CONTINUE
            NBRE2 = IDEC(4)
            DO 38 J=5,6
               IF ( IDEC(J) .NE. NBRE2 ) ICOUP = 1
   38      CONTINUE
         ELSE IF ( NCGE .EQ. 7 ) THEN
            DO 39 J=1,NBAR
               J1    = NARHEX(2*J-1)
               J2    = NARHEX(2*J  )
               IEX1  = ISOMD(J1)
               IEX2  = ISOMD(J2)
               CODEA = MIN(IEX1,IEX2) * NP1 + MAX(IEX1,IEX2)
               CALL RECCOD(CODE1,CODE2,NA,CODEA,KAR)
               IDEC(J) = ARETG(KAR,4)
   39       CONTINUE
            NBRE1 = IDEC(1)
            IF ( IDEC(3)  .NE. NBRE1 ) ICOUP = 1
            IF ( IDEC(9)  .NE. NBRE1 ) ICOUP = 1
            IF ( IDEC(11) .NE. NBRE1 ) ICOUP = 1
            NBRE2 = IDEC(2)
            IF ( IDEC(4)  .NE. NBRE2 ) ICOUP = 1
            IF ( IDEC(10)  .NE. NBRE2 ) ICOUP = 1
            IF ( IDEC(12) .NE. NBRE2 ) ICOUP = 1
            NBRE3 = IDEC(5)
            IF ( IDEC(6)  .NE. NBRE3 ) ICOUP = 1
            IF ( IDEC(7)  .NE. NBRE3 ) ICOUP = 1
            IF ( IDEC(8) .NE. NBRE3 ) ICOUP = 1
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
