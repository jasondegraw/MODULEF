      SUBROUTINE AUTOM1(ICHOIX,LIGNE,COOL,NMNOEL,INTER,DECAL,
     +                  NREFPC,NBRLIG,LISTLI,
     +                  NS1L,NBRNOE,NOF,NOFAP,COORD,COMPR)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : REMPLIR LES TABLEAUX NOF COORD NOFAP
C ---
C PARAMETRES D ENTREE :
C --------------------
C     ICHOIX  : NUMERO DE LA METHODE
C     LIGNE  : TABLEAU DESCRIPTIF DES LIGNES ( NOELIG ... NFRONT )
C     COOL   : COORDONNEES DES POINTS DES LIGNES
C     NMNOEL : NOMBRE DE NOEUDS MAXIMUM D' UNE LIGNE
C     INTER  : NUMEROS DES POINTS CARACTERISTIQUES DES LIGNES
C     DECAL  : DECALAGE DANS INTER ( 1 DEPART NORMAL)
C     NREFPC : NUMERO REFERENCE DES POINTS CARACTERISTIQUES DU MAILLAGE
C     NBRLIG : NOMBRE DE LIGNES DU SOUS DOMAINE
C     LISTLI : LISTE DES NUMEROS DE LIGNE DU SOUS DOMAINE
C     NS1L   : NUMERO DU SENS DE TRAITEMENT DE LA PREMIERE LIGNE
C     NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER
C PARAMETRES DE SORTIE
C --------------------
C     NOF    : REFRENCES DES POINTS  DU CONTOUR
C     NOFAP  : REFRENCES DES ARETES DU CONTOUR
C     COORD  : COORDONNEES DES POINTS DU CONTOUR
C     COMPR  : VRAI SI ON DETECTE DEUX LIGNES DE CONTOUR IDENTIQUES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL GEORGE INRIA 1983
C     MODIF  P. SAUTON 1996             
C .....................................................................
      LOGICAL COMPR
      DIMENSION LIGNE(5,*),LISTLI(*),NOF(*),NOFAP(*),
     +          COORD(2,*),NREFPC(*),COOL(*) 
      INTEGER CODFRO,INTER(*),BASE,DECAL
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(' %% ERREUR AUTOM1 : LA LIGNE ',I6,' D'' EXTREMITES',2E15.7
     +       ,5X,2E15.7/9X,I3,'-IEME LIGNE DU CONTOUR N'' EST PAS LA SUI
     +TE DE LA PRECEDENTE D'' EXTREMITES',2E15.7/)
  300 FORMAT(' ** AVERTISSEMENT : LE',I6,'-IEME NOEUD N'' A PAS DE NUMER
     +O FRONTIERE'/' IL EST CONSIDERE COMME INTERNE.')
C
C    INITIALISATION DE NOF  POUR VERIFICATION ULTERIEURE
C    ---------------------------------------------------  
      BASE = -123456
      IF ( NBRLIG .EQ. 1 .AND. ICHOIX .NE. 3) NBRNOE = NBRNOE + 1
      DO 1 I=1,NBRNOE
         NOF(I) = BASE 
    1 CONTINUE 
C
C    POUR NS1L > 0 LA PREMIERE LIGNE EST PARCOURUE DANS LE SENS DONNE
C              < 0 ELLE EST PARCOURUE DANS LE SENS INVERSE
C    TRAITEMENT DES NBRLIG LIGNES DU SOUS-DOMAINE
C    ----------------------------------------------------------------
      IS0    = 1
      COMPR  = .FALSE.
      I1     = -1
      IACOOL = 1
      IARET  = 0  
      DO 22 I=1,NBRLIG 
         NOLIGN = LISTLI(I)
C
C     SI 2 LIGNES DU CONTOUR SONT IDENTIQUES => COMPR=.TRUE.
C     C-A-D QUE LES MEMES SOMMETS SERONT IDENTIFIES
C     ------------------------------------------------------
         IF ( COMPR ) GO TO 5
         DO 2 N=1,NBRLIG
            IF ( NOLIGN .EQ. LISTLI(N) ) I1 = I1 + 1
    2    CONTINUE
         IF ( I1 ) 4,4,3
    3    COMPR=.TRUE.
    4    I1=-1
    5    NOELIG = LIGNE(1,NOLIGN)
         NEXTR1 = LIGNE(2,NOLIGN)
         NEXTR2 = LIGNE(3,NOLIGN)
         NFRONT = LIGNE(4,NOLIGN)
         CODFRO = LIGNE(5,NOLIGN)
         IACOLS = IACOOL + 2 * ( NOLIGN - 1 ) * NMNOEL
         IACOLI = IACOLS
C
         IF ( I .NE. 1 ) GO TO 9
C
C       I EST EGAL A 1,TRAITEMENT DE LA PREMIERE LIGNE
C       ----------------------------------------------
         IF ( NS1L ) 6,7,7
    6    IACOLI = IACOLS + 2 * NOELIG - 2
         GO TO 8
    7    IACOLI = IACOLS
    8    X2 = COOL(IACOLI)
         Y2 = COOL(IACOLI+1)
         IF ( NS1L ) 10,9,9
    9    X1 = COOL(IACOLI)
         Y1 = COOL(IACOLI+1)
         IF ( X1 .NE. X2 ) GO TO 10
         IF ( Y1 .NE. Y2 ) GO TO 10
C       LE SENS DE LA LIGNE EST DIRECT
         NS1L = 1
         IF ( I .EQ. 1 ) NEXTL1 = NEXTR1
         GO TO 11
C       LE SENS DE LA LIGNE N EST PAS DIRECT
   10    IACOLI = IACOLS + 2 * NOELIG - 2
         X1 = COOL(IACOLI)
         Y1 = COOL(IACOLI+1)
         IF ( X1 .NE. X2 ) GO TO 25
         IF ( Y1 .NE. Y2 ) GO TO 25
         IF ( I .EQ. 1 ) NEXTL1 = NEXTR2
         NS1L = -1 
C         SWAP !
         N      = NEXTR1
         NEXTR1 = NEXTR2
         NEXTR2 = N
         GO TO 11
   25    N = IACOLS
         WRITE (IMPRIM,100) NOLIGN,COOL(N),COOL(N+1),X1,Y1,I,X2,Y2
         STOP
C
C       INITIALISATION DE NOF
C       ---------------------
   11    N   = NOELIG - 2  
C        --- PREMIER POINT INTERNE ---
         IS1 = IS0 + 1 
C        --- DERNIER POINT INTERNE ---
         IS2 = IS0 + N
C        --- SUIVANT DU DERNIER POINT INTERNE ---
         IS3 = IS2 + 1
         IF ( NEXTR1 .EQ. NEXTR2 ) IS3 = 1 
         IF ( N ) 14,14,12
C
C       EXISTENCE DE NOEUDS ENTRE LES EXTREMITES
C       ----------------------------------------
   12    CONTINUE
         IF ( ICHOIX .NE. 5 ) THEN 
            IF ( CODFRO .EQ. - 1 ) THEN 
               IDEC = INTER(NOLIGN) - 1 
            END IF 
            JJ = IS2
            DO 13 II=IS1,IS2 
               IF ( CODFRO .NE. -1 ) THEN
                  NOF(II) = NFRONT 
               ELSE IF ( NS1L .GT. 0 ) THEN 
                  IDEC     = IDEC + 1 
CC                  NPOIN    = INTER( IDEC - DECAL + 1 )
                  NPOIN    = INTER( IDEC )
                  NOF(II)  = NREFPC(NPOIN) 
               ELSE IF ( NS1L .LT. 0 ) THEN
                  IDEC     = IDEC + 1 
CCC                  NPOIN    = INTER( IDEC - DECAL + 1 ) 
                  NPOIN    = INTER( IDEC ) 
                  NOF(JJ)  = NREFPC(NPOIN) 
                  JJ = JJ - 1 
               END IF
               IARET = IARET + 1
               NOFAP(IARET) = NFRONT
   13       CONTINUE
         ELSE
            DO 131 II = IS1,IS2
               NOF(II) = NFRONT
  131       CONTINUE
         END IF
   14    NOF(IS0) = NREFPC(NEXTR1)
         NOF(IS3) = NREFPC(NEXTR2)
         IF ( ICHOIX .NE. 5 ) THEN
            IARET = IARET + 1
            NOFAP(IARET) = NFRONT
         END IF
C
C       INITIALISATION DU TABLEAU COORD
C       -------------------------------
         IF ( ICHOIX .GE. 4  .AND.  I .EQ. NBRLIG ) IS2 = IS3
         IF ( I .EQ. NBRLIG .AND. NEXTR2 .NE. NEXTL1) THEN
              IS2 = IS3
         ENDIF
         IF ( NS1L ) 19,17,17
   17    DO 18 II=IS0,IS2
            III = (II-IS0) * 2
            COORD(1,II) = COOL(IACOLI+III)
            COORD(2,II) = COOL(IACOLI+III+1)
   18    CONTINUE
         X2 = COOL(IACOLI+2*NOELIG-2)
         Y2 = COOL(IACOLI+2*NOELIG-1)
         GO TO 21
C
   19    DO 20 II=IS0,IS2
            III = (IS0-II) * 2
            COORD(1,II) = COOL(IACOLI+III)
            COORD(2,II) = COOL(IACOLI+III+1)
   20    CONTINUE
         IACOLI = IACOOL + 2 * ( NOLIGN - 1 ) * NMNOEL
         X2 = COOL(IACOLI)
         Y2 = COOL(IACOLI+1)
   21    IS0= IS3
CC         IF ( I .EQ. NBRLIG .AND. NEXTR2 .NE. NEXTL1) THEN
CC            PRINT*, 'AUTOM1 CONTOUR OUVERT'
CC            III = (IS0-II) * 2
CC            PRINT*, 'II',II
CC            COORD(1,II) = COOL(IACOLI+III)
CC            COORD(2,II) = COOL(IACOLI+III+1)
CC          ENDIF

   22 CONTINUE
C
C    VERIFICATION DU CONTOUR
C    -----------------------
      IF ( ICHOIX .EQ. 3  .AND. NEXTR2 .NE. NEXTL1) THEN
C         LE CONTOUR EST OUVERT
         NBRNOE = -NBRNOE
      ELSE
         NBRNOE = IS2
      ENDIF
C    VERIFICATION SI TOUTES LES EXTREMITES ONT UN NUMERO DE REFERENCE
C    ----------------------------------------------------------------
      DO 24 I=1,IS2
         IF ( NOF(I) .EQ. BASE ) THEN
            WRITE (IMPRIM,300) I
            NOF(I) = 0
         END IF
   24 CONTINUE
C
C    COURBE FERMEE OU NON
C    --------------------
CPP      IF ( ICHOIX .GE. 4 ) THEN
C      IF ( ICHOIX .GE. 3 ) THEN
C          PRINT*, 'COURBE FERMEE'
C         COMPR = .FALSE.
C        EPS   = 0.1E-05
C         X1 = COORD(1,1)
C         Y1 = COORD(2,1)
C C        X2 = COORD(1,IS3)
C         Y2 = COORD(2,IS3)
C         D  = ABS( X1 - X2 )
C         IF ( D .LE. EPS ) THEN
C              D = ABS( Y1 - Y2 )
C              IF ( D .LE. EPS ) THEN
C                 COMPR = .TRUE.
CC                 NBRNOE = NBRNOE - 1
CC              END IF
CC         END IF
CC      ELSE
CC         NBRNO1 = NBRNOE + 1
CC         NOF( NBRNO1) = NOF(1)
CC     END IF
      END
