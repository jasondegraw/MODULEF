      SUBROUTINE QUALN1(NDIM,SEUIL,NCOPNP,NOP5,COOR,NE,NP)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : QUALITE DES ELEMENTS
C ---   ( TRIANGLES, QUADRANGLES, .... A COMPLETER )
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------  
C SEUIL : POUR COMPTER LES ELEMENTS PLUS "MAUVAIS" QUE SEUIL
C COOR  : COORDONNEES DES POINTS DU MAILLAGE
C NE    : NOMBRE D'ELEMENTS DU MAILLAGE 
C NP    : NOMBRE DE POINTS DU MAILLAGE
C NDIM  : DIMENSION DE L'ESPACE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  NGUYEN SYLVIA        SIMULOG        (07/84)
C ...................................................................
      DIMENSION COOR(NDIM,NP)
      INTEGER   NOP5(*)
      INTEGER   NOPO(20),NONO(20),MAUVAI
      DIMENSION COORP(60)
      INTEGER   LISTET(10),LISTEQ(10),LISTES(10)
C      INTEGER   LISTEP(10),LISTEH(10)
      DIMENSION CRITER(11)
C      
  103 FORMAT(' LES ',I6,' ELEMENTS DE TYPE TRIANGLE :')
  104 FORMAT(' LES ',I6,' ELEMENTS DE TYPE QUADRANGLE :') 
  105 FORMAT(' LES ',I6,' ELEMENTS DE TYPE TETRAEDRE :') 
  106 FORMAT(' LES ',I6,' ELEMENTS DE TYPE PENTAEDRE :') 
  107 FORMAT(' LES ',I6,' ELEMENTS DE TYPE HEXAEDRE :') 
  200 FORMAT(/' ** MAILLAGE OK (SURFACES (VOLUMES) POSITIFS)'/)
  202 FORMAT(/' %% MAILLAGE FAUX : ',
     +       'IL Y A DES ELEMENTS DE SURFACE OU VOLUME NEGATIF'/) 
  203 FORMAT(/' %% MAILLAGE FAUX : ',
     +       'IL Y A DES ELEMENTS CROISES'/) 
  204 FORMAT(/' ** MAILLAGE SUSPECT : ',
     +       'IL Y A DES ELEMENTS NON CONVEXES'/) 
  302 FORMAT(' SURFACE DE L''ELEMENT ',I6,' ( CODE ',I6,') : ',G15.7)
  312 FORMAT(' L''ELEMENT ',I6,' ( CODE ',I6,
     +                                    ') A UNE SURFACE NEGATIVE')
  303 FORMAT(' VOLUME DE L''ELEMENT  ',I6,' ( CODE ',I6,') : ',G15.7)
  304 FORMAT(' ELEMENT CROISE       ',I6,' ( CODE ',I6,') : ',G15.7)
  305 FORMAT(' ELEMENT NON CONVEXE  ',I6,' ( CODE ',I6,') : ',G15.7)
  600 FORMAT(' IL Y A ',I6,' ELEMENTS DE TYPE NON TRAITE')
 1000 FORMAT(' QUALITES EXTREMES       : ',F15.7,1X,F15.7)
 1002 FORMAT(' REPARTITION PAR TRANCHE : ',5I8/
     +       '                           ',5I8//) 
 1003 FORMAT(' IL Y A ',I6,' ELEMENTS DE QUALITE MOINS BONNE QUE ',
     +          G15.7)
C
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')  
C
      CALTMI = 1.E+10
      CALTMA = 0.
      CALQMI = 1.E+10
      CALQMA = 0. 
      CALSMI = 1.E+10
      CALSMA = 0. 
C      CALPMI = 1.E+10
C      CALPMA = 0. 
C      CALHMI = 1.E+10
C      CALHMA = 0. 
      DO 1 I=1,10
         LISTET(I)  = 0
         CRITER(I) = FLOAT(I) - 1. 
         LISTEQ(I)  = 0
         LISTES(I)  = 0
C         LISTEP(I)  = 0
C         LISTEH(I)  = 0
    1 CONTINUE
      CRITER(11) = CALTMI
      NETRI = 0
      NEQUA = 0
      NETET = 0 
      NEPEN = 0
      NEHEX = 0
      NEREST = 0
C
      IA = 1
C      
      IVOL = 0 
      ICRO = 0
      ICON = 0 
      MAUVAI = 0
      DO 12 I=1,NE 
         CALL CLNO5C(NDIM,NCOPNP,NOP5,IA,NCGE,NDSDE,NNO,NONO,NPO,NOPO,
     +               COOR,COORP)
         IF ( NCGE .EQ. 3 ) THEN  
C           -----------------------------
C           ------   UN TRIANGLE   ------
C           -----------------------------
            NETRI = NETRI + 1 
            CALL MESELE(COOR,NOPO,1,CALT,SURFAC,IRET) 
            IF ( IRET .NE. 0 ) THEN 
               IVOL = IVOL + 1 
               WRITE (IMPRIM,302) I,NCGE,SURFAC
            END IF
            CALT = 1. / CALT 
            IF ( CALT .GT. SEUIL ) MAUVAI = MAUVAI + 1 
            DO 2 J=1,10
               IF ( CALT.GT.CRITER(J) .AND. CALT.LE.CRITER(J+1) ) THEN
                  LISTET(J) = LISTET(J) + 1
                  GO TO 3
               END IF
    2       CONTINUE
    3       CONTINUE
            CALTMI = MIN(CALTMI,CALT)
            CALTMA = MAX(CALTMA,CALT)
         ELSE IF ( NCGE .EQ. 4 ) THEN  
C           -------------------------------
C           ------   UN QUADRANGLE   ------ 
C           -------------------------------
            NEQUA = NEQUA + 1 
            CALL MESELQ(COOR,NOPO,1,CALT,SURFAC,IRET) 
            IF ( IRET .EQ. 2 ) THEN 
               IVOL = IVOL + 1 
               WRITE (IMPRIM,312) I,NCGE
            END IF
            IF ( IRET .EQ. 3 ) THEN 
               ICRO = ICRO + 1 
               WRITE (IMPRIM,304) I,NCGE
            END IF
            IF ( IRET .EQ. 1 ) THEN 
               ICON = ICON + 1 
               WRITE (IMPRIM,305) I,NCGE
            END IF
            CALT = 1. / CALT
            IF ( CALT .GT. SEUIL ) MAUVAI = MAUVAI + 1 
            DO 4 J=1,10
               IF ( CALT.GT.CRITER(J) .AND. CALT.LE.CRITER(J+1) ) THEN
                  LISTEQ(J) = LISTEQ(J) + 1
                  GO TO 5
               END IF
    4       CONTINUE
    5       CONTINUE
            CALQMI = MIN(CALQMI,CALT)
            CALQMA = MAX(CALQMA,CALT)
         ELSE IF ( NCGE .EQ. 5 ) THEN  
C           ------------------------------
C           ------   UN TETRAEDRE   ------ 
C           ------------------------------
            NETET = NETET + 1 
            CALL MESELT(COOR,NOPO,1,CALT,SURFAC,IRET)
            IF ( IRET .EQ. 1 ) THEN 
               IVOL = IVOL + 1 
               WRITE (IMPRIM,303) I,NCGE,SURFAC
            END IF
            IF ( CALT .GT. SEUIL ) MAUVAI = MAUVAI + 1 
            DO 6 J=1,10  
               IF ( CALT.GT.CRITER(J) .AND. CALT.LE.CRITER(J+1) ) THEN
                  LISTES(J) = LISTES(J) + 1
                  GO TO 7
               END IF
    6       CONTINUE
    7       CONTINUE
            CALSMI = MIN(CALSMI,CALT)
            CALSMA = MAX(CALSMA,CALT)
         ELSE IF ( NCGE .EQ. 6 ) THEN 
C           ------------------------------ 
C           ------   UN PENTAEDRE   ------ 
C           ------------------------------
            NEPEN = NEPEN + 1 
            CALL MESELP(COOR,NOPO,1,CALT,SURFAC,IRET)
            IF ( IRET .EQ. 1 ) THEN 
               IVOL = IVOL + 1 
               WRITE (IMPRIM,303) I,NCGE,SURFAC
            END IF
            IF ( IRET .EQ. 3 ) THEN 
               ICRO = ICRO + 1 
               WRITE (IMPRIM,304) I,NCGE,SURFAC
            END IF
            IF ( IRET .EQ. 2 ) THEN 
               ICON = ICON + 1 
               WRITE (IMPRIM,305) I,NCGE,SURFAC
            END IF
C            DO 8 J=1,10  
C               IF ( CALT.GT.CRITER(J) .AND. CALT.LE.CRITER(J+1) ) THEN
C                  LISTEP(J) = LISTEP(J) + 1
C                  GO TO 9
C               END IF
C    8       CONTINUE
C    9       CONTINUE
C            CALPMI = MIN(CALPMI,CALT)
C            CALPMA = MAX(CALPMA,CALT)
         ELSE IF ( NCGE .EQ. 7 ) THEN 
C           ----------------------------- 
C           ------   UN HEXAEDRE   ------ 
C           -----------------------------
            NEHEX = NEHEX + 1 
            CALL MESELH(COOR,NOPO,1,CALT,SURFAC,IRET)
            IF ( IRET .EQ. 1 ) THEN 
               IVOL = IVOL + 1 
               WRITE (IMPRIM,303) I,NCGE,SURFAC
            END IF
            IF ( IRET .EQ. 3 ) THEN 
               ICRO = ICRO + 1 
               WRITE (IMPRIM,304) I,NCGE,SURFAC
            END IF
            IF ( IRET .EQ. 2 ) THEN 
               ICON = ICON + 1 
               WRITE (IMPRIM,305) I,NCGE,SURFAC
            END IF
C            DO 10 J=1,10  
C               IF ( CALT.GT.CRITER(J) .AND. CALT.LE.CRITER(J+1) ) THEN
C                  LISTEH(J) = LISTEH(J) + 1
C                  GO TO 11
C               END IF
C   10       CONTINUE
C   11       CONTINUE
C            CALHMI = MIN(CALHMI,CALT)
C            CALHMA = MAX(CALHMA,CALT)
         ELSE  
C           --------------------------------------------
C           ------   AUTRE TYPE : NON PROGRAMME   ------ 
C           -------------------------------------------- 
            NEREST = NEREST + 1 
         END IF
   12 CONTINUE 
      IMA = 0
      IF ( IVOL .NE. 0 ) THEN
         WRITE (IMPRIM,202) 
         IMA = 1
      END IF 
      IF ( ICRO .NE. 0 ) THEN
         WRITE (IMPRIM,203)
         IMA = 1
      END IF 
      IF ( ICON .NE. 0 ) THEN
         WRITE (IMPRIM,204) 
         IMA = 1 
      END IF
      IF ( IMA .EQ. 0 ) THEN
         WRITE (IMPRIM,200)
      END IF
      IF ( NETRI .NE. 0 ) THEN
         WRITE (IMPRIM,103)  NETRI
         WRITE (IMPRIM,1000) CALTMI,CALTMA
         WRITE (IMPRIM,1002) LISTET 
      END IF
      IF ( NEQUA .NE. 0 ) THEN
         WRITE (IMPRIM,104)  NEQUA
         WRITE (IMPRIM,1000) CALQMI,CALQMA
         WRITE (IMPRIM,1002) LISTEQ
      END IF
      IF ( NETET .NE. 0 ) THEN
         WRITE (IMPRIM,105)  NETET
         WRITE (IMPRIM,1000) CALSMI,CALSMA
         WRITE (IMPRIM,1002) LISTES
      END IF 
      IF ( NEPEN .NE. 0 ) THEN
         WRITE (IMPRIM,106)  NEPEN 
C         WRITE (IMPRIM,1000) CALPMI,CALPMA
C         WRITE (IMPRIM,1002) LISTEP
      END IF
      IF ( NEHEX .NE. 0 ) THEN
         WRITE (IMPRIM,107)  NEHEX 
C         WRITE (IMPRIM,1000) CALHMI,CALHMA
C         WRITE (IMPRIM,1002) LISTEH
      END IF
      WRITE (IMPRIM,1003) MAUVAI,SEUIL
      IF ( NEREST .NE. 0 ) THEN
         WRITE (IMPRIM,600)  NEREST
      END IF
      END
