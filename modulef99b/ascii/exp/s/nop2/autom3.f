      SUBROUTINE AUTOM3(LIGNE,COOL,NMNOEL,INTER,
     +                  NREFPC,NBRLIG,LISTLI,
     +                  NS1L,NBRNOE,NOF,NOFAP,COORD,IPOIN,NBPOIN,
     +                  IPOINC,FRON,LFRON)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : REMPLIR LES TABLEAUX NOF COORD NOFAP POUR CHAQUE COMPOSANTE
C ---
C PARAMETRES D ENTREE :
C --------------------
C     LIGNE  : TABLEAU DESCRIPTIF DES LIGNES ( NOELIG ... NFRONT )
C     COOL   : COORDONNEES DES POINTS DES LIGNES
C     NMNOEL : NOMBRE DE NOEUDS MAXIMUM D' UNE LIGNE
C     INTER  : NUMEROS DES POINTS CARACTERISTIQUES DES LIGNES
C     NREFPC : NUMERO REFERENCE DES POINTS CARACTERISTIQUES DU MAILLAGE
C     NBRLIG : NOMBRE DE LIGNES DU SOUS DOMAINE
C     LISTLI : LISTE DES NUMEROS DE LIGNE DU SOUS DOMAINE
C     NS1L   : NUMERO DU SENS DE TRAITEMENT DE LA PREMIERE LIGNE
C     NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER
C     NBPOIN : NOMBRE DE POINTS DE LA GEOMETRIE
C
C PARAMETRES DE SORTIE
C --------------------
C     NOF    : REFRENCES DES POINTS  DU CONTOUR
C     NOFAP  : REFRENCES DES ARETES DU CONTOUR
C     COORD  : COORDONNEES DES POINTS DU CONTOUR
C     IPOIN  : TABLEAU SERVANT A REPERER LES POINTS DE LA GEOMETRIE
C     IPOINC : NOMBRE DE POINS DU CONTOUR
C     FRON   : DESCRIPTION DES ARETES DU CONTOUR
C     LFRON  : NOMBRE D"ARETES DU CONTOUR
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P SAUTON  SIMULOG 95
C .....................................................................
      IMPLICIT NONE
      INTEGER LIGNE,NMNOEL,INTER,NREFPC,NBRLIG,LISTLI,
     +        NS1L,NBRNOE,NOF,NOFAP,IPOIN,NBPOIN,IPOINC,FRON,LFRON  
      REAL    COOL, COORD
      LOGICAL COMPR
      DIMENSION LIGNE(5,*),COOL(*),INTER(*),NREFPC(*), LISTLI(*),
     +          NOF(*),NOFAP(*),COORD(2,*), IPOIN(NBPOIN),FRON(2,*)
C
      INTEGER LECTEU, IMPRIM, FILUNI
C
      INTEGER BASE,CODFRO,IS0, I1, IACOOL, IARET, I, NOLIGN, NEXTR1,
     +        NEXTR2,NFRONT,IACOLS, IACOLI,NEXTL1, N, IS1, IS2, IS3,
     +        NUMPT, IDEC, JJ, II, NUMARE,NOELIG, III, NPOIN, NEXTF
      REAL    X2, Y2, X1, Y1 
C
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C
  100 FORMAT(' %% ERREUR AUTOM3 : LA LIGNE ',I6,' D'' EXTREMITES',2E15.7
     +       ,5X,2E15.7/9X,I3,'-IEME LIGNE DU CONTOUR N'' EST PAS LA SUI
     +TE DE LA PRECEDENTE D'' EXTREMITES',2E15.7/)
  300 FORMAT(' ** AVERTISSEMENT : LE',I6,'-IEME NOEUD N'' A PAS DE NUMER
     +O FRONTIERE'/' IL EST CONSIDERE COMME INTERNE.')
C
C    INITIALISATION DE NOF  POUR VERIFICATION ULTERIEURE
C    ---------------------------------------------------  
      BASE = -123456
      DO 1 I=1,NBRNOE
         NOF(I) = BASE 
    1 CONTINUE 
      NUMARE = 0
      NUMPT  = 0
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
         IF ( .NOT. COMPR ) THEN
            DO 2 N=1,NBRLIG
               IF ( NOLIGN .EQ. LISTLI(N) ) I1 = I1 + 1
    2       CONTINUE
            IF ( I1 .GT. 0) THEN
              COMPR=.TRUE.
            ENDIF
            I1=-1
         ENDIF
         NOELIG = LIGNE(1,NOLIGN)
         NEXTR1 = LIGNE(2,NOLIGN)
         NEXTR2 = LIGNE(3,NOLIGN)
         NFRONT = LIGNE(4,NOLIGN)
         CODFRO = LIGNE(5,NOLIGN)
         IACOLS = IACOOL + 2 * ( NOLIGN - 1 ) * NMNOEL
         IACOLI = IACOLS
C
         IF ( I .EQ. 1 ) THEN
C
C       I EST EGAL A 1,TRAITEMENT DE LA PREMIERE LIGNE
C       ----------------------------------------------
            IF ( NS1L .LT. 0) THEN
               IACOLI = IACOLS + 2 * NOELIG - 2
            ELSE
               IACOLI = IACOLS
            ENDIF
            X2 = COOL(IACOLI)
            Y2 = COOL(IACOLI+1)
         ELSE
            NS1L = 0
         ENDIF
C
         IF ( NS1L .GE. 0) THEN 
            X1 = COOL(IACOLI)
            Y1 = COOL(IACOLI+1)
            IF ( X1 .NE. X2 .OR. Y1 .NE. Y2 ) THEN
               NS1L = -1
            ELSE
C              LE SENS DE LA LIGNE EST DIRECT
               NS1L = 1
               IF ( I .EQ. 1 ) NEXTL1 = NEXTR1
            ENDIF
         ENDIF
         IF ( NS1L .LT. 0) THEN 
C            LE SENS DE LA LIGNE N EST PAS DIRECT
               IACOLI = IACOLS + 2 * NOELIG - 2
               X1 = COOL(IACOLI)
               Y1 = COOL(IACOLI+1)
               IF ( X1 .NE. X2 .OR. Y1 .NE. Y2) THEN
C                Les LIGNES NE SONT PAS CONSECUTIVES
                    N = IACOLS
                    WRITE (IMPRIM,100) NOLIGN,COOL(N),
     +                     COOL(N+1),X1,Y1,I,X2,Y2
                    CALL TILT('AUTOM3')
               ENDIF
               IF ( I .EQ. 1 ) NEXTL1 = NEXTR2
C         SWAP !
               N      = NEXTR1
               NEXTR1 = NEXTR2
               NEXTR2 = N
         ENDIF
C
C    POUR DES LIGNES CONSECUTIVES NE COMMENCANT PAS PAR LE MEME
C    POINT (COORD ID MAIS NUM DIFFERENT)
         IF ( I .NE. 1 ) NEXTR1 = NEXTF
C    ON INITIALISE POUR LA LIGNE SUIVANTE LE NUM DU PT DE DEPART
         NEXTF = NEXTR2
C
C       INITIALISATION DE NOF
C       ---------------------
         N   = NOELIG - 2  
C        --- PREMIER POINT INTERNE ---
         IS1 = IS0 + 1 
C        --- DERNIER POINT INTERNE ---
         IS2 = IS0 + N
C        --- SUIVANT DU DERNIER POINT INTERNE ---
         IS3 = IS2 + 1
         IF ( NEXTR1 .EQ. NEXTR2 ) IS3 = 1 
C
C       EXISTENCE DE NOEUDS ENTRE LES EXTREMITES
C       ----------------------------------------
         NUMARE = NUMARE + 1
         IF ( IPOIN(NEXTR1) .EQ. 0) THEN
C    LE POINT N'A PAS ENCORE ETE RENCONTRE
            NUMPT = NUMPT + 1
            IPOIN(NEXTR1)  = NUMPT + IPOINC
            COORD(1,NUMPT) = COOL(IACOLI)
            COORD(2,NUMPT) = COOL(IACOLI+1)
            NOF(NUMPT)     = NREFPC(NEXTR1)
         ENDIF
         FRON(1,NUMARE) = IPOIN(NEXTR1)
         NOFAP(NUMARE)  = NFRONT
C
         IF ( N .GT. 0  ) THEN 
            JJ = IS2
            IF ( CODFRO .NE. -1 ) THEN
               DO 13 II=IS1,IS2 
C               CE N'EST PAS UNE LIGNE BRISEE
                  IF (NS1L .LT. 0) THEN
                     III = (IS0-II) * 2
                  ELSE
                     III = (II-IS0) * 2
                  ENDIF
                  NUMPT = NUMPT + 1
                  COORD(1,NUMPT) = COOL(IACOLI+III)
                  COORD(2,NUMPT) = COOL(IACOLI+III+1)
                  FRON(2,NUMARE) = NUMPT + IPOINC
                  NUMARE = NUMARE + 1
                  FRON(1,NUMARE) = NUMPT + IPOINC
                  NOFAP(NUMARE)  = NFRONT
                  NOF(NUMPT)     = NFRONT
C               NOF(II) = NFRONT 
 13            CONTINUE
            ELSE 
               IF (NS1L .LT. 0) THEN
                  IDEC = INTER(NOLIGN) + 1 +IS2 -IS1
               ELSE
                  IDEC = INTER(NOLIGN) -1
               ENDIF
               DO 14 II=IS1,IS2
                  IF (NS1L .LT. 0) THEN
                     IDEC     = IDEC - 1 
                     NPOIN    = INTER( IDEC )
                  ELSE
                     IDEC     = IDEC + 1 
                     NPOIN    = INTER( IDEC )
                  ENDIF
                  IF ( IPOIN(NPOIN) .EQ. 0) THEN
C               LE POINT N'A PAS ENCORE ETE RENCONTRE
                    NUMPT = NUMPT + 1
                    FRON(2,NUMARE) = NUMPT + IPOINC
                    NUMARE = NUMARE + 1
                    FRON(1,NUMARE) = NUMPT + IPOINC
                    NOFAP(NUMARE)  = NFRONT
                    IPOIN(NPOIN)   = NUMPT + IPOINC
                    NOF(NUMPT)     = NREFPC(NPOIN)
                    IF (NS1L .LT. 0) THEN
                      III = (IS0-II) * 2
                    ELSE
                       III = (II-IS0) * 2
                    ENDIF
                    COORD(1,NUMPT) = COOL(IACOLI+III)
                    COORD(2,NUMPT) = COOL(IACOLI+III+1)
                  ELSE 
C              LE POINT A DEJA ETE RENCONTRE
                    FRON(2,NUMARE) = IPOIN(NPOIN)
                    NUMARE = NUMARE + 1
                    FRON(1,NUMARE) = IPOIN(NPOIN)
                    NOFAP(NUMARE)  = NFRONT
                  ENDIF
 14            CONTINUE
            END IF
C
         ENDIF
C
         IF (NS1L .LT. 0) THEN
            IACOLI = IACOOL + 2 * ( NOLIGN - 1 ) * NMNOEL
            X2 = COOL(IACOLI)
            Y2 = COOL(IACOLI+1)
         ELSE
            X2 = COOL(IACOLI+2*NOELIG-2)
            Y2 = COOL(IACOLI+2*NOELIG-1)
         ENDIF
C
         IF ( IPOIN(NEXTR2) .EQ. 0) THEN
C    LE POINT N'A PAS ENCORE ETE RENCONTRE
            NUMPT = NUMPT + 1
            IPOIN(NEXTR2)  = NUMPT + IPOINC
            NOF(NUMPT)     = NREFPC(NEXTR2)
            COORD(1,NUMPT) = X2
            COORD(2,NUMPT) = Y2
         ENDIF
         FRON(2,NUMARE) = IPOIN(NEXTR2)
C
C
   22 CONTINUE
C
C    VERIFICATION DU CONTOUR
C    -----------------------
      IF ( NEXTR2 .EQ. NEXTL1) THEN
C         LE CONTOUR EST FERME
C         NBRNOE = NUMARE + 1
         NBRNOE = NUMARE 
      ENDIF
C
C    VERIFICATION SI TOUTES LES EXTREMITES ONT UN NUMERO DE REFERENCE
C    ----------------------------------------------------------------
      DO 24 I=1,IS2
         IF ( NOF(I) .EQ. BASE ) THEN
            WRITE (IMPRIM,300) I
            NOF(I) = 0
         END IF
   24 CONTINUE
C
C   MISE A JOUR DU NB D'ARETES ET DU NB POINTS DU CONTOUR
      LFRON = LFRON + NUMARE
      IPOINC =  IPOINC + NUMPT
      END

