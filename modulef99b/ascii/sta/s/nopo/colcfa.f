      SUBROUTINE COLCFA(TABFAG,NF,ARFA,ARETG,NA,XYZG,IMPRE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : GENERER LES CORDONNEES DES POINTS INTERNES AUX FACES
C     ---
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     IN :
C     --
C         NF     : NOMBRE DE FACES
C         NA     : NOMBRE D'ARETES
C         ARETG  : LE TABLEAU GENERAL DES ARETES
C         TABFAG : TABLEAU GENERAL DES FACES GROSSIERES A DECOUPER
C         ARFA   : POINTEUR FACES --> ARETES
C     OUT :
C     ---
C         XYZG   : TABLEAU REMPLI POUR LES POINTS CREES
C     REMARQUE :
C     --------   ON TRAITE LES TRIANGLES, QUADRANGLES ET FACES
C                TRIANGULAIRES ET QUADRANGULAIRES .
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G. INRIA 1988
C     .................................................................
      PARAMETER ( LONG=102 )
C     !!!!!!!!!     100 POINTS AU PLUS PAR ARETES   !!!!!!!!!!!!!!!!!!!
      INTEGER ARETG(NA,*),TABFAG(NF,*),ARFA(4,*)
      INTEGER ISOM(4),NARET(4),NBPOAR(4),CANDID(2)
      REAL XYZ1(3,LONG),XYZ2(3,LONG),XYZ3(3,LONG),XYZ4(3,LONG)
      REAL    XYZG(3,*)
C
  100 FORMAT(/' ******************************************** '/
     +        ' ** COLCFA : CREATION DES POINTS INTERNES AUX ',I6,
     +        ' FACES GROSSIERES ** '/
     +        ' ******************************************** '/)
  101 FORMAT(' *  FACE  *  LISTE NOEUDS INTERNES ')
  103 FORMAT(' FACE ',I6,8(I6)/9X,8(I6))
  104 FORMAT(10X,I6,' : ',3G15.7,2X)
  105 FORMAT(' %% COLCFA : FACE ',I6,' DE CODE ',I6,' IMPOSSIBLE')
C
      IMPRIM = IINFO('IMPRIMANTE')
C     --------------------------------------
C     ------   TRAITEMENT DES FACES   ------
C     --------------------------------------
      DO 20 I=1,NF
         NCGE   = TABFAG(I,1)
         NUMERO = TABFAG(I,8)
C        ---   NUMERO ( ET SENS DE PARCOURT ) DES ARETES           ---
         NB = NBARET(NCGE)
         DO 1 K=1,NB
            NARET(K) = ARFA(K,I)
    1    CONTINUE
C        ---   REMPLISSAGE DANS L'ORDRE DES DONNEES PUIS CREATION  ---
         IF ( NCGE .EQ. 3 ) THEN
C           ----------------------------------------------------------
C           ------        TRIANGLE OU FACE TRIANGULAIRE         ------
C           ----------------------------------------------------------
            DO 31 K=1,NB
               NAR = NARET(K)
               IF ( NAR .LT. 0 ) THEN
                  NAR = - NAR
                  ISOM(K) = ARETG(NAR,2)
               ELSE
                  ISOM(K) = ARETG(NAR,1)
               END IF
   31       CONTINUE
            IMIN = MIN ( ISOM(1) , ISOM(2) , ISOM(3) )
            IMAX = MAX ( ISOM(1) , ISOM(2) , ISOM(3) )
            INDMI = 0
            INDMA = 0
            DO 32 K=1,NB
               IF ( ISOM(K) .EQ. IMIN ) INDMI = K
               IF ( ISOM(K) .EQ. IMAX ) INDMA = K
   32       CONTINUE
            INDP = 0
            DO 33 K=1,3
               IF ( K .NE. INDMI .AND. K .NE. INDMA ) THEN
                  INDP = K
               END IF
   33       CONTINUE
            INDMA = INDP
C           ---   INDMI ET INDMA SONT LES SOMMETS DE L'ARETE 1  ---
            INDAR = 0
            DO 34 K=1,NB
               NAR  = ABS( NARET(K) )
               IEX1 = ARETG(NAR,1)
               IEX2 = ARETG(NAR,2)
               IF ( ISOM(INDMI) .EQ. IEX1 ) THEN
                  IF ( ISOM(INDMA) .EQ. IEX2 ) THEN
                     INDAR = K
                     GO TO 35
                  END IF
               END IF
   34       CONTINUE
C           ---   NUMAR1 EST LE NUMERO DE L'ARETE 1             ---
   35       CONTINUE
            NUMAR1 = ABS( NARET(INDAR) )
C           ---   LA SUIVANTE ---
            INDAR1 = INDAR
            INDAR  = INDAR1 - 1
            IF ( INDAR .LE. 0 ) INDAR = 3
            NUMAR2 = ABS( NARET(INDAR) )
            IF ( ARETG(NUMAR2,1) .NE. ARETG(NUMAR1,2) ) THEN
               INDAR = INDAR1 + 1
               IF ( INDAR .GT. 3 ) INDAR = 1
               NUMAR2 = ABS( NARET(INDAR) )
            END IF
C           ---   LA SUIVANTE ---
            INDAR2 = INDAR
            INDAR  = INDAR2 - 1
            IF ( INDAR .LE. 0 ) INDAR = 3
            NUMAR3 = ABS( NARET(INDAR) )
            IF (      ARETG(NUMAR3,1) .NE. ARETG(NUMAR1,1)
     +           .OR. NUMAR3          .EQ. NUMAR1 ) THEN
               INDAR = INDAR2 + 1
               IF ( INDAR .GT. 3 ) INDAR = 1
               NUMAR3 = ABS( NARET(INDAR) )
            END IF
C           ---   LES 3 ARETES SONT NUMAR1,2,3                  ---
C           ---   REMPLIR XYZ1,2,3 ET NB1  ------------------------
            NB1    = ARETG(NUMAR1,4) + 2
            DO 36 J=1,NB1
               DO 36 K=1,3
                  XYZ1(K,J) = 0.
                  XYZ2(K,J) = 0.
                  XYZ3(K,J) = 0.
   36       CONTINUE
C           ------   PREMIERE ARETE   ------
            DO 37 J=2,NB1-1
               DO 37 K=1,3
                  NUM = ARETG(NUMAR1,4+J)
                  XYZ1(K,J) = XYZG(K,NUM)
   37       CONTINUE
            DO 38 K=1,3
               NUM1 = ARETG(NUMAR1,1)
               XYZ1(K,1)   = XYZG(K,NUM1)
               NUM2 = ARETG(NUMAR1,2)
               XYZ1(K,NB1) = XYZG(K,NUM2)
   38       CONTINUE
C           ------   DEUXIEME ARETE   ------
            INV2 = 0
            IF ( ARETG(NUMAR2,1) .NE. NUM2 ) INV2 = 1
            IF ( INV2 .EQ. 0 ) THEN
               DO 39 J=2,NB1-1
                  DO 39 K=1,3
                     NUM = ARETG(NUMAR2,4+J)
                     XYZ2(K,J) = XYZG(K,NUM)
   39          CONTINUE
               DO 391 K=1,3
                  NUM1 = ARETG(NUMAR2,1)
                  XYZ2(K,1)   = XYZG(K,NUM1)
                  NUM2 = ARETG(NUMAR2,2)
                  XYZ2(K,NB1) = XYZG(K,NUM2)
  391          CONTINUE
            ELSE
               DO 392 J=2,NB1-1
                  DO 392 K=1,3
                     NUM = ARETG(NUMAR2,5+NB1-J)
                     XYZ2(K,J) = XYZG(K,NUM)
  392          CONTINUE
               DO 393 K=1,3
                  NUM2 = ARETG(NUMAR2,2)
                  XYZ2(K,1)   = XYZG(K,NUM2)
                  NUM1 = ARETG(NUMAR2,1)
                  XYZ2(K,NB1) = XYZG(K,NUM1)
  393          CONTINUE
            END IF
C           ------   TROISIEME ARETE   ------
            INV3 = 0
            IF ( ARETG(NUMAR3,2) .NE. NUM2 ) INV3 = 1
            IF ( INV3 .EQ. 0 ) THEN
               DO 394 J=2,NB1-1
                  DO 394 K=1,3
                     NUM = ARETG(NUMAR3,4+J)
                     XYZ3(K,J) = XYZG(K,NUM)
  394          CONTINUE
               DO 395 K=1,3
                  NUM1 = ARETG(NUMAR3,1)
                  XYZ3(K,1)   = XYZG(K,NUM1)
                  NUM2 = ARETG(NUMAR3,2)
                  XYZ3(K,NB1) = XYZG(K,NUM2)
  395          CONTINUE
            ELSE
               DO 396 J=2,NB1-1
                  DO 396 K=1,3
                     NUM = ARETG(NUMAR3,5+NB1-J)
                     XYZ3(K,J) = XYZG(K,NUM)
  396          CONTINUE
               DO 397 K=1,3
                  NUM2 = ARETG(NUMAR3,2)
                  XYZ3(K,1)   = XYZG(K,NUM2)
                  NUM1 = ARETG(NUMAR3,1)
                  XYZ3(K,NB1) = XYZG(K,NUM1)
  397          CONTINUE
            END IF
            CALL CORFA3(NB1,XYZ1,XYZ2,XYZ3,XYZG,NUMERO)
         ELSE IF ( NCGE .EQ. 4 ) THEN
C           ----------------------------------------------------------
C           ------      QUADRANGLE OU FACE QUADRANGULAIRE       ------
C           ----------------------------------------------------------
            DO 41 K=1,NB
               NAR = NARET(K)
               IF ( NAR .LT. 0 ) THEN
                  NAR = - NAR
                  ISOM(K) = ARETG(NAR,2)
               ELSE
                  ISOM(K) = ARETG(NAR,1)
               END IF
               NBPOAR(K) = ARETG(NAR,4)
   41       CONTINUE
            IMIN = MIN ( ISOM(1) , ISOM(2) , ISOM(3) , ISOM(4) )
C            INDMI = 0
C            DO 42 K=1,NB
C               IF ( ISOM(K) .EQ. IMIN ) INDMI = K
C   42       CONTINUE
C            INEXT = MAX ( ISOM(1) , ISOM(2) , ISOM(3) , ISOM(4) )
            NUMAR = 0
            DO 43 K=1,4
               NAR = ABS( NARET(K) )
               IEX1 = ARETG(NAR,1)
               IF ( IMIN .EQ. IEX1 ) THEN
                  NUMAR = NUMAR + 1
                  CANDID(NUMAR) = K
               END IF
   43       CONTINUE
            K   = CANDID(1)
            NAR = ABS ( NARET(K) )
            IEX21 = ARETG(NAR,2)
            K   = CANDID(2)
            NAR = ABS ( NARET(K) )
            IEX22 = ARETG(NAR,2)
            IF ( IEX21 .LT. IEX22 ) THEN
               INDAR = CANDID(1)
            ELSE
               INDAR = CANDID(2)
            END IF
C           ---   NUMAR1 EST LE NUMERO DE L'ARETE 1             ---
  431       CONTINUE
            NUMAR1 = ABS( NARET(INDAR) )
            NUM2 = ARETG(NUMAR1,2)
C           ---   LA SUIVANTE ---
            INDAR1 = INDAR
            INDAR  = INDAR + 1
            IF ( INDAR .GT. 4 ) INDAR = 1
            NUMAR2 = ABS( NARET(INDAR) )
            IEX1 = ARETG(NUMAR2,1)
            IEX2 = ARETG(NUMAR2,2)
            IF ( IEX1 .NE. NUM2 .AND. IEX2 .NE. NUM2 ) THEN
               INDAR = INDAR1 - 1
               IF ( INDAR .LE. 0 ) INDAR = 4
               NUMAR2 = ABS( NARET(INDAR) )
            END IF
C           ---   LA SUIVANTE ---
            INDAR1 = INDAR
            INDAR  = INDAR + 1
            IF ( INDAR .GT. 4 ) INDAR = 1
            NUMAR3 = ABS( NARET(INDAR) )
            NUMAR = NUMAR3
            IF ( NUMAR .EQ. NUMAR1 ) THEN
               INDAR = INDAR1 - 1
               IF ( INDAR .LE. 0 ) INDAR = 4
               NUMAR3 = ABS( NARET(INDAR) )
            END IF
C           ---   LA SUIVANTE ---
            INDAR1 = INDAR
            INDAR  = INDAR + 1
            IF ( INDAR .GT. 4 ) INDAR = 1
            NUMAR4 = ABS( NARET(INDAR) )
            NUMAR = NUMAR4
            IF ( NUMAR .EQ. NUMAR2 ) THEN
               INDAR = INDAR1 - 1
               IF ( INDAR .LE. 0 ) INDAR = 4
               NUMAR4 = ABS( NARET(INDAR) )
            END IF
C           ---   LES 4 ARETES SONT NUMAR1,2,3,4                ---
C           ---   REMPLIR XYZ1,2,3,4 ET NB1 ,NB2 ------------------
            NB1    = ARETG(NUMAR1,4) + 2
            NB2    = ARETG(NUMAR2,4) + 2
            DO 45 J=1,MAX(NB1,NB2)
               DO 45 K=1,3
                  XYZ1(K,J) = 0.
                  XYZ2(K,J) = 0.
                  XYZ3(K,J) = 0.
                  XYZ4(K,J) = 0.
   45       CONTINUE
C           ------   PREMIERE ARETE   ------
            DO 46 J=2,NB1-1
               DO 46 K=1,3
                  NUM = ARETG(NUMAR1,4+J)
                  XYZ1(K,J) = XYZG(K,NUM)
   46       CONTINUE
            DO 47 K=1,3
               NUM1 = ARETG(NUMAR1,1)
               XYZ1(K,1)   = XYZG(K,NUM1)
               NUM2 = ARETG(NUMAR1,2)
               XYZ1(K,NB1) = XYZG(K,NUM2)
   47       CONTINUE
C           ------   DEUXIEME ARETE   ------
            INV2 = 0
            IF ( ARETG(NUMAR2,1) .NE. NUM2 ) INV2 = 1
            IF ( INV2 .EQ. 0 ) THEN
               DO 48 J=2,NB2-1
                  DO 48 K=1,3
                     NUM = ARETG(NUMAR2,4+J)
                     XYZ2(K,J) = XYZG(K,NUM)
   48          CONTINUE
               DO 49 K=1,3
                  NUM1 = ARETG(NUMAR2,1)
                  XYZ2(K,1)   = XYZG(K,NUM1)
                  NUM2 = ARETG(NUMAR2,2)
                  XYZ2(K,NB2) = XYZG(K,NUM2)
   49          CONTINUE
            ELSE
               DO 491 J=2,NB2-1
                  DO 491 K=1,3
                     NUM = ARETG(NUMAR2,5+NB2-J)
                     XYZ2(K,J) = XYZG(K,NUM)
  491          CONTINUE
               DO 492 K=1,3
                  NUM1 = ARETG(NUMAR2,2)
                  XYZ2(K,1)   = XYZG(K,NUM1)
                  NUM2 = ARETG(NUMAR2,1)
                  XYZ2(K,NB2) = XYZG(K,NUM2)
  492          CONTINUE
            END IF
C           ------   TROISIEME ARETE   ------
            INV3 = 1
            IF ( ARETG(NUMAR3,1) .NE. NUM2 ) THEN
               INV3 = 0
            END IF
            IF ( INV3 .EQ. 0 ) THEN
               DO 493 J=2,NB1-1
                  DO 493 K=1,3
                     NUM = ARETG(NUMAR3,4+J)
                     XYZ3(K,J) = XYZG(K,NUM)
  493          CONTINUE
               DO 494 K=1,3
                  NUM1 = ARETG(NUMAR3,1)
                  XYZ3(K,1)   = XYZG(K,NUM1)
                  NUM2 = ARETG(NUMAR3,2)
                  XYZ3(K,NB1) = XYZG(K,NUM2)
  494          CONTINUE
            ELSE
               DO 495 J=2,NB1-1
                  DO 495 K=1,3
                     NUM = ARETG(NUMAR3,5+NB1-J)
                     XYZ3(K,J) = XYZG(K,NUM)
  495          CONTINUE
               DO 496 K=1,3
                  NUM1 = ARETG(NUMAR3,2)
                  XYZ3(K,1)   = XYZG(K,NUM1)
                  NUM2 = ARETG(NUMAR3,1)
                  XYZ3(K,NB1) = XYZG(K,NUM2)
  496          CONTINUE
            END IF
C           ------   QUATRIEME ARETE   ------
            INV4 = 1
            IF ( ARETG(NUMAR4,1) .NE. NUM1 ) INV4 = 0
            IF ( INV4 .EQ. 0 ) THEN
               DO 497 J=2,NB2-1
                  DO 497 K=1,3
                     NUM = ARETG(NUMAR4,4+J)
                     XYZ4(K,J) = XYZG(K,NUM)
  497          CONTINUE
               DO 498 K=1,3
                  NUM1 = ARETG(NUMAR4,1)
                  XYZ4(K,1)   = XYZG(K,NUM1)
                  NUM2 = ARETG(NUMAR4,2)
                  XYZ4(K,NB2) = XYZG(K,NUM2)
  498          CONTINUE
            ELSE
               DO 499 J=2,NB2-1
                  DO 499 K=1,3
                     NUM = ARETG(NUMAR4,5+NB2-J)
                     XYZ4(K,J) = XYZG(K,NUM)
  499          CONTINUE
               DO 500 K=1,3
                  NUM2 = ARETG(NUMAR4,2)
                  XYZ4(K,1)   = XYZG(K,NUM2)
                  NUM1 = ARETG(NUMAR4,1)
                  XYZ4(K,NB2) = XYZG(K,NUM1)
  500          CONTINUE
            END IF
            CALL CORFA4(NB1,NB2,XYZ1,XYZ2,XYZ3,XYZ4,XYZG,NUMERO)
         ELSE
            WRITE (IMPRIM,105) I,NCGE
         END IF
   20 CONTINUE
C
      IF ( IMPRE .LT. 0 ) THEN
         WRITE (IMPRIM,100) NF
         WRITE (IMPRIM,101)
         DO 50 I=1,NF
            NB = TABFAG(I,3)
            WRITE (IMPRIM,103) I,(TABFAG(I,7+K),K=1,NB)
            NUMERO = TABFAG(I,8)
            DO 40 J=1,NB
               NUM = NUMERO + J - 1
               WRITE (IMPRIM,104) NUM,(XYZG(K,NUM),K=1,3)
   40       CONTINUE
   50    CONTINUE
      END IF
      END
