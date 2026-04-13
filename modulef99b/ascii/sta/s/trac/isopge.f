      SUBROUTINE ISOPGE(M,NOP2,COOR4,NOP5,IOPTRA,TARET,LARET,COOB,VALEUR
     +                   ,NUMERO,SPECTR,VALIMP,COLIMP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DU TRACE
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NUMERO : NUMERO DU MAILLAGE ( 1 A 10 ) A TRACE
C  NOP2,COOR4 ET COOB,NOP5 : POUR CE CAS
C  TARET(4:LARET) : TABLEAUX DES ARETES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER PL. GEORGE      INRIA 1986
C  ...................................................................
      PARAMETER (MAXISO=200)
      DIMENSION M(*),NOP2(*),COOR4(*),NOP5(*),COOB(*),VALEUR(*),
     +              VALIMP(10),INDIC(10)
      INTEGER TARET(4,LARET),PILE,SPECTR,COLIMP(0:10),COL(MAXISO),
     +        FLENBR,COULRF
      CHARACTER*40 TEXTE
      DIMENSION IOPTRA(8)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,FFIL(40)
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      COMMON/ MANFLE / COOFLE(6,100),FLENBR
C     ------------------------------------------------------------------
C     ------   DEFINITION DE LA FENETRE POUR LE DESSIN DE L'OBJET   ----
C     ------------------------------------------------------------------
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      X1 = XMIF(IFEN)
      X2 = XMAF(IFEN)
      Y1 = YMIF(IFEN)
      Y2 = YMAF(IFEN)
      CALL FENTR2(X1,X2,Y1,Y2)
      CALL FENTRI(X1,X2,Y1,Y2)
      CALL THICK(0.01)
C     ------------------------------------------------------------------
C     ------   DEFINITION DU MASQUE                      ---------------
C     ------------------------------------------------------------------
      NUMMA = PILE(NUMERO)
      X1 = XMIM(NUMERO,NUMMA)
      X2 = XMAM(NUMERO,NUMMA)
      Y1 = YMIM(NUMERO,NUMMA)
      Y2 = YMAM(NUMERO,NUMMA)
      CALL MASQU2(X1,X2,Y1,Y2)
      CALL MASQUI(X1,X2,Y1,Y2)
C     ------   TRACE DES NUMEROS :
      IEN = IOPTRA(3)
      ITY = IOPTRA(4)
      IELEGS = IELEG
      IF ( IEZOOM .EQ. 2  .OR.  IEZOOM .EQ. 4 ) THEN
         IELEG = 0
      END IF
C     ------------------------------------------------------------------
C     -----------   LES DIFFERENTS TYPES DE TRACES           -----------
C     ------------------------------------------------------------------
C     ------   MAILLAGE SEUL   ------
C     ------   TYPE DE TRAIT :
      ITRAIT = IOPTRA(5)
      IA5 = 1
      IF ( IOPTRA(1) .NE. 0 ) THEN
C     ------   MAILLAGE SEUL    ---------------------------------------
         IF ( IOPTRA(1) .NE. 4 ) THEN
C        --- TRIANGULATION (1) CONTOUR (2) FRONTIERES REFERENCEES (3) :
          ITRAC = IOPTRA(1)
          CALL TRNOTR(M,NOP2,NOP5,IA5,COOR4,TARET,LARET,IEN,ITY,ITRAC,
     +                ITRAIT)
         ELSE
C        ---   TRACE D'UN SHRINK :
          CALL TRNOSH(M,NOP2,NOP5,IA5,COOR4,TARET,LARET,SHRINK,IEN,ITY,
     +                ITRAIT)
         END IF
      END IF
      IF ( IOPTRA(2) .NE. 0 ) THEN
C           ---  ISOVALEURS   -----------------------------------------
          ITRAIT = IOPTRA(6)
          IMARQ  = IOPTRA(7)
          IPRES = 2
          IF (IOPTRA(2) .EQ. 1 .OR. IOPTRA(2) .EQ. 3) IPRES = 1
          CALL ISOPIS(M,NOP2,NOP5,COOR4,COOB,IELEM,IPRES,
     +            INDIC,LINDIC,IEQUI,COL,VALEUR,NEQUI,ITRAIT,IMARQ,
     +            SPECTR,COLIMP,VALIMP,IOPTRA(8))
C     --- AFFICHAGE DES POINTAGES MANUELS
C         MODIF SALTEL POUR AVOIR UNE TAILLE PLUS PETITE ET ADAPTEE
          CALL DRW3TX((YMAF(IFEN)-YMIF(IFEN))*0.0125,0.,0)
          DO 220 I = 1 , FLENBR
            X = COOFLE(1,I)
            Y = COOFLE(2,I)
C            LONG = NINT( COOFLE(4,I) )
C            WRITE ( TEXTE , '(G10.4)' ) COOFLE(5,I)
C            LONG=LONGG(TEXTE)
C            LONG=10
            CALL ENCOD(DBLE(COOFLE(5,I)),1.D-5,TEXTE,LONG)
            INDICE = NINT(COOFLE(6,I))
            ICOL =COULRF(INDICE)
            IF (INDICE .EQ. 0) ICOL =0
            CALL LIGH3( -1 ,-1 , ICOL )
            CALL TXT2D(TEXTE,LONG,X,Y)
  220     CONTINUE
          CALL LIGH3( -1 ,-1 , COULRF(-1))
          IF ( SPECTR .EQ. -1000 ) RETURN
      ENDIF
C
C     ------   EPAISSEUR DU TRAIT                       ------
      CALL THICK(0.5)
C     ------   TRACE DU CADRE DE LA ZONE DU DESSIN      ------
      IF ( IEZOOM .NE. 2  .AND.  IEZOOM .NE. 4 )THEN
C        COULEUR DES LIMITS
         CALL LIGH3(-1,-1,COULRF(-2))
         CALL LIMITS(0)
      ENDIF
      CALL THICK(0.01)
C     -----------      LEGENDE      ------------------------------------
      IF ( IELEG .EQ. 0 ) THEN
         IELEG = IELEGS
         RETURN
      END IF
      IELEG = IELEGS
      CALL THICK(0.01)
      ILEG = 1
      CALL ISOPLE(IOPTRA,NOP2,COL,VALEUR,ILEG,IEN)
      ILEG = 2
      IF ( IOPTRA(2) .NE. 0 ) ILEG = - 2
      CALL ISOPLE(IOPTRA,NOP2,COL,VALEUR,ILEG,IEN)
      END
