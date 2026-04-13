      SUBROUTINE TRAPGE(M,NREF,COOR4,NPOINT,LIGNE,COOLN,NLDM,NMNOEL,
     +                  IOPTRA,NUMERO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : APPEL DU TRACE POUR TRPOIN (POINTS ET/OU LIGNES)
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  NUMERO : NUMERO DU FICHIER ( 1 A 10 ) A TRACER
C  COOR4 NREF NPOINT : POUR CE CAS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE      INRIA         1987
C                G. ARNAUD       LET POITIERS  1991
C  ...................................................................
      DIMENSION M(*),COOR4(2,NPOINT),NREF(NPOINT),DIRECR(3),POSIT(3)
      DIMENSION COOLN(2,NMNOEL,NLDM),LIGNE(5,NLDM)
      CHARACTER*4 TEXTE
      EXTERNAL COULRF
      INTEGER PILE,COULRF
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDI23
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRZ /IEZOOM,FFIL(40)
C     ------------------------------------------------------------------
C     ------   DEFINITION DE LA FENETRE POUR LE DESSIN DE L'OBJET   ----
C     ------------------------------------------------------------------
      NDI23 = 2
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
C     ------------------------------------------------------------------
C     -----------   LES DIFFERENTS TYPES DE TRACES           -----------
C     ------------------------------------------------------------------
      IELEGS = IELEG
      INFT = MAX ( X2 - X1 , Y2 - Y1 ) / 250.
      SUPT = 7. * INFT
      SAUTX = SUPT
      DIRECR(1) = SAUTX
      DIRECR(2) = 0.
      DIRECR(3) = 0.
      POSIT(3) = 0.
C     ------------------------------------------------------------------
C     --------      TRACE DES POINTS    --------------------------------
C     ------------------------------------------------------------------
      IF ( IOPTRA .EQ. 1 .OR. IOPTRA .EQ. 7 ) THEN
C        ---   POINTS REPERES PAR UN SYMBOLE      ---
         TEXTE(1:1) = '+'
         NBRE = 1
         DO 1 J=1,NPOINT
            POSIT(1) = COOR4(1,J)
            POSIT(2) = COOR4(2,J)
            CALL TRNOCA(TEXTE(1:1),NBRE,POSIT,DIRECR,DIRECR)
    1    CONTINUE
C     ------------------------------------------------------------------
      ELSE IF ( IOPTRA .EQ. 2 . OR.  IOPTRA .EQ. 8 ) THEN
C        ---   POINTS REPERES PAR LEUR NUMERO     ---
         DO 2 J=1,NPOINT
            TEXTE = ' '
            WRITE ( TEXTE,'(I4)' ) J
            DO 21 K=1,4
               IF ( TEXTE(K:K) .NE. ' ' .AND. TEXTE(K:K) .NE. '0' )
     +         GO TO 22
   21       CONTINUE
   22       CONTINUE
            NBRE = 5 - K
            POSIT(1) = COOR4(1,J)
            POSIT(2) = COOR4(2,J)
            CALL TRNOCA(TEXTE(K:4),NBRE,POSIT,DIRECR,DIRECR)
    2    CONTINUE
C     ------------------------------------------------------------------
      ELSE IF ( IOPTRA .EQ. 3 .OR.  IOPTRA .EQ. 9 ) THEN
C        ---   POINTS REPERES PAR LEUR REFERENCE  ---
         DO 3 J=1,NPOINT
            TEXTE = ' '
            WRITE ( TEXTE,'(I4)' ) NREF(J)
            DO 31 K=1,4
               IF ( TEXTE(K:K) .NE. ' ' ) GO TO 32
   31       CONTINUE
   32       CONTINUE
            NBRE = 5 - K
            POSIT(1) = COOR4(1,J)
            POSIT(2) = COOR4(2,J)
            CALL TRNOCA(TEXTE(K:4),NBRE,POSIT,DIRECR,DIRECR)
    3    CONTINUE
      END IF
C     ------------------------------------------------------------------
C     --------      TRACE DES LIGNES    --------------------------------
C     ------------------------------------------------------------------
C     ------   EPAISSEUR DU TRAIT  -------------------------------------
      CALL THICK(0.01)
C     ------------------------------------------------------------------
      IF ( IOPTRA .GE. 4 ) THEN
C        ---   LIGNES TRACEES   ---
          DO 42 NL=1,NLDM
             NNL = LIGNE(1,NL)
C             NRF = LIGNE(4,NL)      OPTIM
             NUMREF = NL
             CALL LIGH3(-1,-1,COULRF(-2))
             CALL MOV2TO(COOLN(1,1,NL),COOLN(2,1,NL))
             IF ( LIGNE(5,NL) .EQ. 0 ) THEN
               CALL LIN2TO(COOLN(1,NNL,NL),COOLN(2,NNL,NL))
C              ---  NUMEROS AU MILIEU DU SEGMENT DE DROITE
               POSIT(1) = (COOLN(1,1,NL)+COOLN(1,NNL,NL))*.5
               POSIT(2) = (COOLN(2,1,NL)+COOLN(2,NNL,NL))*.5
             ELSE
               DO 41 IJ=2,NNL
                  CALL LIN2TO(COOLN(1,IJ,NL),COOLN(2,IJ,NL))
   41          CONTINUE
               MNL = ( 1 + NNL ) / 2
C              --- NUMEROS AU MILIEU DU SEGMENT MILIEU DE LA COURBE
               POSIT(1) = (COOLN(1,MNL,NL)+COOLN(1,MNL+1,NL))*.5
               POSIT(2) = (COOLN(2,MNL,NL)+COOLN(2,MNL+1,NL))*.5
             END IF
             IF ( IOPTRA .EQ. 4  .OR.  IOPTRA .EQ.7 ) GOTO 42
C     ------------------------------------------------------------------
             IF ( IOPTRA .EQ. 5  .OR. IOPTRA .EQ. 8 ) THEN
C            ---   NUMERO DES LIGNES TRACES  ---
                NUMREF = NL
                CALL THICK(0.01)
C     ------------------------------------------------------------------
             ELSE IF ( IOPTRA .EQ. 6  .OR. IOPTRA .EQ. 9 ) THEN
C            ---   REFERENCE DES LIGNES TRACEES  ---
                 NUMREF = LIGNE(4,NL)
                 CALL THICK(0.2)
             END IF
             TEXTE = ' '
             WRITE ( TEXTE,'(I4)' ) NUMREF
             DO 411 K=1,4
                IF ( TEXTE(K:K) .NE. ' ' .AND. TEXTE(K:K) .NE. '0' )
     +          GO TO 412
  411           CONTINUE
  412        CONTINUE
             NBRE = 5 - K
             IF ( NBRE .NE. 0 ) THEN
                 CALL LIGH3(-1,-1,COULRF(-2))
                 CALL TRNOCA(TEXTE(K:4),NBRE,POSIT,DIRECR,DIRECR)
                 ENDIF
C     ------------------------------------------------------------------
   42        CONTINUE
      END IF
C     ------   EPAISSEUR DU TRAIT                       ------
      CALL THICK(0.5)
C     ------------------------------------------------------------------
C     ------   TRACE DU CADRE DE LA ZONE DU DESSIN      ------
C     ------------------------------------------------------------------
      IF ( IEZOOM .NE. 2  .AND.  IEZOOM .NE. 4 )THEN
C        COULEUR DES LIMITS
         CALL LIGH3(-1,-1,COULRF(-2))
         CALL LIMITS(0)
      ENDIF
      CALL THICK(0.01)
C     ------------------------------------------------------------------
C     -----------      LEGENDE      ------------------------------------
C     --------------------- --------------------------------------------
      IF ( IELEG .EQ. 0 ) THEN
         IELEG = IELEGS
         RETURN
      END IF
      IELEG = IELEGS
      CALL THICK(0.01)
      ILEG = 1
      CALL TRPOLE(ILEG,IOPTRA,NPOINT,NLDM)
      ILEG = 2
      CALL TRPOLE(ILEG,IOPTRA,NPOINT,NLDM)
      END
