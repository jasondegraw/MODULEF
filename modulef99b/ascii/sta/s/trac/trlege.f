      SUBROUTINE TRLEGE(IELEG,FCUR,X1,X2,Y1,Y2,TYPELE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACE DES MENU
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1987
C  ...................................................................
      DIMENSION DIRECR(3),POSIT(3),XX(2),YY(2),DECAL(9)
      LOGICAL FCUR
      CHARACTER*40 TEXTE(20),TYPELE*10
C     ------   INITIALISATION  ------
      DO 10 I=1,20
         TEXTE(I) = ' '
   10 CONTINUE
C     ------   ZONE DE TRACE   ------
      CALL FENTR2(X1,X2,Y1,Y2)
      DIFFX = X2 - X1
      DIFFY = Y2 - Y1
      CALL MASQU2(0.,DIFFX,0.,DIFFY)
      CALL THICK(0.5)
C 
      IF ( IELEG .EQ. 1 ) THEN
         CALL LIMITS(0)  
      END IF
      IF ( IELEG .EQ. 0 .AND. FCUR ) THEN
         CALL LIMITS(0)  
      END IF 
C
      CALL THICK(0.01)
      IF ( .NOT. FCUR ) RETURN
C     ------   AFFECTATION DU MENU   ------
      ILANG = IINFO('LANGUE')
      IF ( IELEG .EQ. 1 ) THEN
         TEXTE(6) = ' ZOOM +        : 5 M'
         TEXTE(7) = ' ZOOM -        : 6 '
         IF ( ILANG.EQ.1 ) THEN
            TEXTE(1) = ' END           : 0 '
            TEXTE(2) = ' CONTINUE      : 1 '
            TEXTE(3) = ' NEXT VIEW     : 2 '
            TEXTE(4) = ' PREVIOUS VIEW : 3 '
            TEXTE(5) = ' REFRESH       : 4 '
            TEXTE(8) = ' MOVE A POINT  : 7 '
            TEXTE(9) = ' COPY:SOFT-HARD: 8 9'
         ELSE
            TEXTE(1) = ' FINIR         : 0 '
            TEXTE(2) = ' CONTINUER     : 1 '
            TEXTE(3) = ' VUE SUIVANTE  : 2 '
            TEXTE(4) = ' VUE PRECEDENTE: 3 '
            TEXTE(5) = ' RAFRAICHIR    : 4 '
            TEXTE(8) = ' BOUGER POINT  : 7 '
            TEXTE(9) = ' COPY:SOFT-HARD: 8 9'
         END IF
      ELSE
         DO 1 J=1,9
            DECAL(J) = 20.
    1    CONTINUE
         TEXTE(2) = ' CONTINUE : 1 '
         TEXTE(6) = ' ZOOM + : 5 M'
         DECAL(6) = 17.
         TEXTE(7) = ' ZOOM - : 6 '
         DECAL(7) = 17.
         IF ( ILANG.EQ.1 ) THEN
            TEXTE(1) = ' END : 0 '
            DECAL(1) = 12.
            TEXTE(3) = ' VIEW + 1 : 2 '
            TEXTE(4) = ' VIEW - 1 : 3 '
            TEXTE(5) = ' REFRESH  : 4 '
            TEXTE(8) = ' MOVE : 7   '
            DECAL(8) = 13.
            TEXTE(9) = ' COPY:SOFT-HARD: 8 9'
         ELSE
            TEXTE(1) = ' FINIR : 0 '
            DECAL(1) = 15.
            TEXTE(3) = ' VUE + 1 : 2 '
            DECAL(3) = 19.
            TEXTE(4) = ' VUE - 1 : 3 '
            DECAL(4) = 19.
            TEXTE(5) = ' RAFRAICHIR : 4'
            DECAL(5) = 23.
            TEXTE(8) = ' BOUGER : 7 '
            DECAL(8) = 17.
            TEXTE(9) = ' COPY:SOFT-HARD: 8 9'
         END IF
      END IF
C     ------   LES DIFFERENTS MENUS   ------
      IF ( TYPELE .EQ. 'MAILDEF2D ' ) THEN 
C     ---------------------------------   MAILLAGE 2D ( TRNOLE )   -----
           TEXTE(8) = '               '
      ELSE IF ( TYPELE .EQ. 'MAILCOOR2D' ) THEN
C     ---------------------------------   MAILLAGE 2D ( TRMCLE )   -----
            TEXTE(8) = '              '
      ELSE IF ( TYPELE .EQ. 'VITESSE2D ' ) THEN
C     ---------------------------------  VITESSE 2D ( TRMCLE )   ----- 
          IF ( IELEG .EQ. 1 ) THEN
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' VECTOR        : 7 X A Z '
             ELSE
                TEXTE(8) = ' VECTEUR       : 7 X A Z '
             END IF  
          ELSE  
             DECAL(8) = 25.
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' VECTOR : 7 X A Z '
             ELSE
                TEXTE(8) = ' VECTEUR : 7 X A Z '
             END IF  
          END IF
      ELSE IF ( TYPELE .EQ. 'CONTRAIN2D' ) THEN
C     ---------------------------------   CONTRAINTE 2D ( TRSTLE )   ---
            TEXTE(8) = '              '
      ELSE IF ( TYPELE .EQ. 'TEMPERAT2D' ) THEN
C     ---------------------------------   TEMPERATURE 2D ( TRSTLE )   --
            TEXTE(8) = '              '
      ELSE IF ( TYPELE .EQ. 'FLUX2D    ' ) THEN
C     ---------------------------------   FLUX 2D ( TRSTLE )   ---
            TEXTE(8) = '              '
      ELSE IF ( TYPELE .EQ. 'COUPES2D  ' ) THEN
C     ---------------------------------   COUPES      ( TRMCLE )   -----
          IF ( IELEG .EQ. 1 ) THEN
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' CUT           : 7 '
             ELSE
                TEXTE(8) = ' COUPE         : 7 '
             END IF
          ELSE
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' CUT     : 7 '
             ELSE
                TEXTE(8) = ' COUPE   : 7 '
             END IF
             DECAL(8) = 14.
          END IF
      ELSE IF ( TYPELE .EQ. 'MAILDEF.3D' ) THEN
C     ------------------------ MAILLAGE ET DEFORMEE 3D ( LEGMC3) ------
          IF ( IELEG .EQ. 1 ) THEN
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(3) = ' VIEW +1  -1   : 2 3'
                TEXTE(4) = ' REFRESH       : 4'
                TEXTE(6) = ' ZOOM +        : 5 '
                TEXTE(5) = ' CUT           : P  T  E  Q'
                TEXTE(7) = ' COORDINATES   : C '
                TEXTE(8) = ' R L U D + -   : ? '
            ELSE
                TEXTE(3) = ' VUE +1 ET -1  : 2 3'
                TEXTE(4) = ' RAFRAICHIR    : 4'
                TEXTE(5) = ' COUPE         : P  T  E  Q'
                TEXTE(6) = ' ZOOM +        : 5 '
                TEXTE(7) = ' COORDONNEES   : C '
                TEXTE(8) = ' D G H B + -   : ? '
             END IF
          ELSE
             DECAL(7) = 22.
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(3) = ' VIEW +1 -1 : 2 3'
                TEXTE(4) = ' REFRESH : 4'
                TEXTE(5) = ' CUT : P  T  E  Q'
                TEXTE(6) = ' ZOOM + : 5 '
                TEXTE(7) = ' COORDINATES : C '
                TEXTE(8) = ' R L U D + - '
             ELSE
                TEXTE(3) = ' VUE +1 -1 : 2 3'
                TEXTE(4) = ' RAFRAICHIR : 4'
                TEXTE(5) = ' COUPE : P  T  E  Q'
                TEXTE(6) = ' ZOOM + : 5 '
                TEXTE(7) = ' COORDONNEES : C'
                TEXTE(8) = ' D G H B + -   '
             END IF
          END IF
      ELSE IF ( TYPELE .EQ. 'VITESSE.3D' ) THEN
C     ---------------------------------   VITESSE 3D ( LEGMC3 ) ------
          IF ( IELEG .EQ. 1 ) THEN
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(3) = ' VIEW +1  -1   : 2 3'
                TEXTE(4) = ' REFRESH       : 4'
                TEXTE(5) = ' CUT           : P  T  E  Q'
                TEXTE(6) = ' ZOOM +        : 5 '
                TEXTE(7) = ' VECTOR VALUE  : 7 X A Z '
                TEXTE(8) = ' R L U D + -   : ? '
            ELSE
                TEXTE(3) = ' VUE +1 ET -1  : 2 3'
                TEXTE(4) = ' RAFRAICHIR    : 4'
                TEXTE(5) = ' COUPE         : P  T  E  Q'
                TEXTE(6) = ' ZOOM +        : 5 '
                TEXTE(7) = ' VALEUR VECTEUR: 7 X A Z '
                TEXTE(8) = ' D G H B + -   : ? '
             END IF
          ELSE
             DECAL(7) = 22.
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(3) = ' VIEW +1 -1 : 2 3'
                TEXTE(4) = ' REFRESH : 4'
                TEXTE(5) = ' CUT : P  T  E  Q'
                TEXTE(6) = ' ZOOM + : 5 '
                TEXTE(7) = ' VECTOR : 7 X A Z '
                TEXTE(8) = ' R L U D + -   '
             ELSE
                TEXTE(3) = ' VUE +1 -1 : 2 3'
                TEXTE(4) = ' RAFRAICHIR : 4'
                TEXTE(5) = ' COUPE : P  T  E Q'
                TEXTE(6) = ' ZOOM + : 5 '
                TEXTE(7) = ' VECTEUR : 7 X A Z '
                TEXTE(8) = ' D G H B + -  '
             END IF
          END IF
      ELSE IF ( TYPELE .EQ. 'ISOVALEURS' ) THEN
C     ---------------------------------   ISOVALEURS  ( TRMCLE )   -----
          IF ( IELEG .EQ. 1 ) THEN
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' VALUE         : 7 S F X A Z W '
             ELSE
                TEXTE(8) = ' VALEUR        : 7 S F X A Z W '
             END IF
          ELSE  
              DECAL(7) = 14.
              DECAL(8) = 27.
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' VALUE : 7 S F X A Z W '
             ELSE
                TEXTE(8) = ' VALEUR : 7 S F X A Z W '
             END IF
          END IF
      ELSE IF ( TYPELE .EQ. 'ISOVAL.3D.' ) THEN
C     --------------------------------- ISOVALEURS 3D ( LEGMC3 ) ------
          IF ( IELEG .EQ. 1 ) THEN
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(3) = ' VIEW +1 AND -1: 2 3'
                TEXTE(4) = ' REFRESH       : 4'
                TEXTE(5) = ' CUT           : P  T  E  Q'
                TEXTE(6) = ' ZOOM +        : 5 '
                TEXTE(7) = ' VALUE         : 7 S F X A Z W C'
                TEXTE(8) = ' R L U D + -   : ? '
            ELSE   
                TEXTE(3) = ' VUE +1 ET -1  : 2 3'
                TEXTE(4) = ' RAFRAICHIR    : 4'
                TEXTE(5) = ' COUPE         : P  T  E  Q'
                TEXTE(6) = ' ZOOM +        : 5 '
                TEXTE(7) = ' VALEUR        : 7 S F X A Z W C'
                TEXTE(8) = ' D G H B + -   : ? '
             END IF
          ELSE
             DECAL(7) = 25.
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(3) = ' VIEW +1 -1 : 2 3'
                TEXTE(4) = ' REFRESH : 4'
                TEXTE(5) = ' CUT : P  T  E Q'
                TEXTE(6) = ' ZOOM + : 5 '
                TEXTE(7) = ' VALUE : 7 S F X A Z C'
                TEXTE(8) = ' R L U D + -  '
             ELSE
                TEXTE(3) = ' VUE +1 -1 : 2 3'
                TEXTE(4) = ' RAFRAICHIR : 4'
                TEXTE(5) = ' COUPE : P  T  E Q'
                TEXTE(6) = ' ZOOM + : 5 '
                TEXTE(7) = ' VALEUR : 7 S F X A Z C'
                TEXTE(8) = ' D G H B + -   '
             END IF
          END IF
      ELSE IF ( TYPELE .EQ. 'POINTSCARA' ) THEN
C     ---------------------------------   POINTS      ( TRPOLE )   -----
          IF ( IELEG .EQ. 1 ) THEN
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' LOCATION      : 7 '
             ELSE
                TEXTE(8) = ' POSITION      : 7 '
             END IF
          ELSE
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' LOCATION : 7 '
             ELSE
                TEXTE(8) = ' POSITION : 7 '
             END IF
             DECAL(8) = 20.
          END IF
      ELSE IF ( TYPELE .EQ. 'MAILLAGE3D' ) THEN
C     ---------------------------------   MAILLAGE 3D ( TRNOL3 )   -----
          IF ( IELEG .EQ. 1 ) THEN
                TEXTE(6) = ' ZOOM +        : 5 '
                TEXTE(7) = ' SECTION       : 6 '
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' R L U D + -   : ? '
             ELSE
                TEXTE(8) = ' D G H B + -   : ? '
             END IF
          ELSE
                TEXTE(6) = ' ZOOM + : 5 '
                TEXTE(7) = ' SECTION : 6 '
             DECAL(7) = 18.
             IF ( ILANG .EQ. 1 ) THEN
                TEXTE(8) = ' R L U D + -  '
             ELSE
                TEXTE(8) = ' D G H B + -  '
             END IF
             DECAL(8) = 23.
          END IF
      ELSE IF ( TYPELE .EQ. 'COURBES   ' ) THEN
C     ---------------------------------   COURBES X,Y ( TRACLE )   -----
          IF ( IELEG .EQ. 1 ) THEN
             TEXTE(6) = ' ZOOM +        : 5 '
             TEXTE(8) = '                   '
          ELSE
             TEXTE(6) = ' ZOOM + : 5 '
             TEXTE(8) = '                   '
          END IF
      ELSE
      END IF
C     ------   TRACE EFFECTIF   ------
      IF ( IELEG .EQ. 1 ) THEN
          SAUTX = DIFFX / 50.
          SAUTY = DIFFY / 19.
          DIRECR(1) = SAUTX
          DIRECR(2) = 0.
          DIRECR(3) = 0.
          POSIT(1) = 2. * SAUTX
          POSIT(2) = DIFFY - 2 * SAUTY
          POSIT(3) = 0.
          DO 2 J=1,9
             CALL TRNOCA(TEXTE(J),32,POSIT,DIRECR,DIRECR)
             POSIT(2) = POSIT(2) - 2. * SAUTY
    2     CONTINUE
       ELSE
          SAUTX = DIFFX / 185.
          SAUTY = DIFFY / 3.
          DIRECR(1) = SAUTX
          DIRECR(2) = 0.
          DIRECR(3) = 0.
          POSIT(1) = SAUTX
          POSIT(2) = SAUTY
          POSIT(3) = 0.
          DO 3 J=1,9
             CALL TRNOCA(TEXTE(J),23,POSIT,DIRECR,DIRECR)
             POSIT(1) = POSIT(1) + DECAL(J) * SAUTX
    3     CONTINUE
      END IF
      END
