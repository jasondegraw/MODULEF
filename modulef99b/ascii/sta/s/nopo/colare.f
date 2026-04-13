      SUBROUTINE COLARE(NUMERO,ARETD,NA,NP,XYZ,XYZINT,ARETG,CODE1,
     +                  CODE2,XYZG,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : TRAITER LES ARETES DONNEES  ( S.P. DE COLIB2 1989 )
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --  NUMERO :  PREMIER NUMERO DE POINTS LIBRE
C         ARETD  : LES ARETES DONNEES
C         NA     : NOMBRE D'ARETES DONNEES
C         XYZINT(3,*) : COORDONNEES DONNEES POUR LES POINTS DES ARETES
C         XYZ(3,*)    : COORDONNEES DES SOMMETS DES ELEMENTS GROSSIERS
C         NP     : NOMBRE DE POINTS SOMMET D'ELEMENTS GROSSIERS
C     OUT :
C     --- ARETG : TABLEAU GENERAL DES ARETES
C            ARETG(I,1)     : EXTREMITE MIN
C            ARETG(I,2)     : EXTREMITE MAX
C            ARETG(I,3)     : CODE DE DECOUPAGE
C            ARETG(I,4)     : NOMBRE DE POINTS HORS EXTREMITES
C            ARETG(I,5)     : REFERENCE
C            ARETG(I,5+.. ) : NUMEROS GLOBAUX DES POINTS DE L'ARETE
C            CODE1(I)       : NUMERO DE L'ARETE I
C            CODE2(I)       : CODAGE DE L'ARETE  ( BASE*MIN + MAX )
C         XYZG(3,*) : LES COORDONNEES FINALES ( SELON ARETG(I,5+..) )
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .................................................................
      INTEGER INTER,INDIC,NPAR,NDEC,INV,IEX1,IEX2,IEXI
      INTEGER ARETD(5,NA)
      REAL    DIFF(3)
      REAL    XYZINT(3,*),XYZ(3,*)
      INTEGER ARETG(NA,*)
      INTEGER CODE1(NA),CODE2(NA)
      REAL    XYZG(3,*)
      COMMON / COLDEB / NPGROS,NPARET,NPFACE,NPINT
C
  100 FORMAT(/' ************************************************* '/
     +        ' ** COLARE : TABLEAU GENERAL DES ',I6,' ARETES  ** '/
     +        ' ************************************************* '/)
  101 FORMAT(' *   NA   *  INV  *   IEX1  *   IEX2  * DECOUPE ',
     +       '*  NBRE  *  REF  *   LISTE  ')
  102 FORMAT(7I9,1X,5(I6))
  103 FORMAT(I9,'  POINT INTERNE NUMERO ',I6,' : ',3G15.7)
  300 FORMAT(' %% ERREUR COLARE : NOMBRE DE POINTS SUR L''ARETE ',I6,
     +       ' ( ',I6,' ) INCOMPATIBLE' )
C
      IMPRIM = IINFO('IMPRIMANTE')
C
      INTER = 1
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,100) NA
         WRITE (IMPRIM,101)
      END IF
C
      DO 1 I=1,NP
         DO 1 K=1,3
         XYZG(K,I) = XYZ(K,I)
    1 CONTINUE
C
      DO 20 I=1,NA
         IEX1 = ARETD(1,I)
         IEX2 = ARETD(2,I)
         INV  = 0
         IF ( IEX2 .LT. IEX1 ) THEN
            INV = 1
            IEXI = IEX2
            IEX2 = IEX1
            IEX1 = IEXI
         END IF
         CODE1(I)    = I
         CODE2(I)    = ( NP + 1 ) * IEX1 + IEX2
         ARETG(I,1) = IEX1
         ARETG(I,2) = IEX2
         NDEC = ARETD(3,I)
         ARETG(I,3) = NDEC
         NPAR = ARETD(4,I)
         IF ( NPAR .LT. 0 ) THEN
            WRITE (IMPRIM,300) I,NPAR
            CALL TILT
         END IF
         DO 2 K=1,3
            DIFF(K) = XYZG(K,IEX2) - XYZG(K,IEX1)
            DIFF(K) = DIFF(K) / ( NPAR + 1 )
    2    CONTINUE
         ARETG(I,4) = NPAR
         ARETG(I,5) = ARETD(5,I)
C
         NUMIMP = NUMERO
         INTER1 = INTER
         DO 7 J=1,NPAR
            ARETG(I,5+J) = NUMERO
            IF ( NDEC .EQ. 1 ) THEN
               IF ( INV .EQ. 0 ) THEN
                  DO 3 K=1,3
                     XYZG(K,NUMERO) = XYZINT(K,INTER)
    3            CONTINUE
               ELSE
                  DO 4 K=1,3
                     INDIC = INTER1 + NPAR - J
                     XYZG(K,NUMERO) = XYZINT(K,INDIC)
    4            CONTINUE
               END IF
               INTER  = INTER + 1
            ELSE
               DO 5 K=1,3
                  XYZG(K,NUMERO) = XYZG(K,IEX1) + J * DIFF(K)
    5          CONTINUE
            END IF
            NUMERO = NUMERO + 1
    7    CONTINUE
         IF ( IMPRE .LT. 0 ) THEN
            WRITE (IMPRIM,102) I,INV,(ARETG(I,J),J=1,NPAR+5)
            DO 10 NUM=NUMIMP,NUMERO-1
               WRITE (IMPRIM,103) I,NUM,(XYZG(K,NUM),K=1,3)
   10       CONTINUE
         END IF
   20 CONTINUE
C
      NPARET = NUMERO - 1
C     ------   TRI DES ARETES PAR LEUR CODE   ------
      CALL TRIEN2(CODE2,CODE1,NA)
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,101)
      END IF
      END
