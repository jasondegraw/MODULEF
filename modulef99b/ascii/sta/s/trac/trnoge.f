      SUBROUTINE TRNOGE(M,NOP2,COOR4,NOP5,IOPTRA,SHRINK,TARET,LARET,
     +                  COOB,NUMERO,RAPORT)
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
C  PROGRAMMEUR : PL. GEORGE      INRIA 1986
C  ...................................................................
      DIMENSION M(*),NOP2(*),COOR4(*),NOP5(*),COOB(*)
      EXTERNAL COULRF
      INTEGER TARET(4,LARET),PILE,COULRF
      DIMENSION IOPTRA(8)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,FFIL(40)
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
      IENS = IEN
      IF ( IOPTRA(1) .NE. 0 ) THEN
C     ------   MAILLAGE SEUL    ---------------------------------------
         ITRAIT = IOPTRA(5)
         IA5 = 1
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
C
      IF ( IOPTRA(2) .NE. 0 ) THEN
C     ------               DEFORME   ----------------------------------
         ITRAIT = IOPTRA(6)
         IA5 = 1
         IF ( IOPTRA(1) .NE. 0 ) IENS = 0
         IF ( IOPTRA(2) .NE. 4 ) THEN
C        --- TRIANGULATION (1) CONTOUR (2) FRONTIERES REFERENCEES (3) :
          ITRAC  = IOPTRA(2)
          CALL TRNOTR(M,NOP2,NOP5,IA5,COOB,TARET,LARET,IENS,ITY,ITRAC,
     +                ITRAIT)
         ELSE
C         ---   TRACE D'UN SHRINK :
          CALL TRNOSH(M,NOP2,NOP5,IA5,COOB,TARET,LARET,SHRINK,IENS,ITY,
     +                ITRAIT)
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
      CALL TRNOLE(NOP2,ILEG,IEN,LARET,RAPORT)
      ILEG = 2
      IF ( IOPTRA(2) .NE. 0 ) ILEG = - 2
      CALL TRNOLE(NOP2,ILEG,IEN,LARET,RAPORT)
      END
