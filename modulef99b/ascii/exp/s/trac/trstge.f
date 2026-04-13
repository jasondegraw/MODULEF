      SUBROUTINE TRSTGE(M,MAI2,MAI3,NELE,MAIC,MAIK,COOR4,MAIL,IOPTRA,
     +              TARET,LARET,NUMERO,DIRMAX,TREMAX,VMIMAX,ISTRES
     +             ,STRESS,NBCROI,NBNUM,ADRENO,INDIC,COL,VALEUR,SPECTR,
     +              VALIMP,COLIMP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DU TRACE MAILLAGE ET CONTRAINTES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NUMERO : NUMERO DU MAILLAGE ( 1 A 10 ) A TRACE
C  MAI2,COOR4 ET COOB,MAIL : POUR CE CAS
C  TARET(4:LARET) : TABLEAUX DES ARETES
C  ADRENO : TABLEAU QUI POINTE SUR LE PREMIER NOEUD DE CHAQUE TYPE
C           D'ELEMENT DANS MAIK
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE      INRIA 1986
C  ...................................................................
      PARAMETER (MAXISO=200)
      DIMENSION M(*),MAI2(*),MAI3(*),MAIC(*),COOR4(*),MAIL(*),NELE(9)
      REAL MAIK(*) ,STRESS(*),VALIMP(10),VALEUR(MAXISO)
      LOGICAL LSHRNK
      EXTERNAL COULRF
      INTEGER TARET(4,LARET),PILE,ISTRES(*),ADRENO(*),COLIMP(0:10)
      INTEGER SPECTR,COL(MAXISO),COULRF
      DIMENSION IOPTRA(8),INDIC(*)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,FFIL(40)
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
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
      IF ( IOPTRA(2) .GT. 0 ) THEN
         CALL TRMCST(IOPTRA,ISTRES,STRESS,COOR4,DIRMAX,TREMAX,VMIMAX,
     +               NBCROI,NBNUM,COL,VALEUR,MAXISO)
      ELSE IF (IOPTRA(2) .EQ. -2 ) THEN
C        TEMPERATURE MIXTE
         ITRAIT = IOPTRA(6)
         IMARQ  = IOPTRA(7)
         LSHRNK = .FALSE.
         IF (IOPTRA(1) .EQ. 4) LSHRNK = .TRUE.
         CALL TRTEIS(M,MAI2,MAI3,MAIC,MAIL,COOR4,STRESS,ISTRES,IELEM,
     +          INDIC,LINDIC,IEQUI,COL,VALEUR,NEQUI,ITRAIT,IMARQ,SPECTR,
     +           LSHRNK,VALIMP,COLIMP,IOPTRA(8))
      ELSE IF (IOPTRA(2) .EQ. -3 ) THEN
C        FLUX CONFORME
         CALL TRSTFL(IOPTRA,STRESS,DIRMAX,NBCROI)
      END IF
C     ------   MAILLAGE SEUL   ------
C     ------   TYPE DE TRAIT :
      ITRAIT = IOPTRA(5)
      IF ( IOPTRA(1) .NE. 0 ) THEN
C     ------   MAILLAGE SEUL    ---------------------------------------
         IF ( IOPTRA(1) .NE. 4 ) THEN
C        --- TRIANGULATION (1) CONTOUR (2) FRONTIERES REFERENCEES (3) :
            ITRAC = IOPTRA(1)
            CALL TRMCTR(M,MAI2,MAI3,MAIC,MAIK,MAIL,COOR4,
     +                  TARET,LARET,IEN,ITY,ITRAC,ITRAIT,
     +                  ADRENO)
         ELSE
C            ---   TRACE D'UN SHRINK :
            CALL TRMCSH(M,MAI2,MAI3,MAIC,MAIK,MAIL,COOR4,TARET,
     +                  LARET,SHRINK,IEN,ITY,ITRAIT,ADRENO)
         END IF
      END IF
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
      CALL TRSTLE(IOPTRA,MAI2,MAI3,COL,VALEUR,NELE,ILEG,IEN,LARET)
      ILEG = 2
      CALL TRSTLE(IOPTRA,MAI2,MAI3,COL,VALEUR,NELE,ILEG,IEN,LARET)
      END
