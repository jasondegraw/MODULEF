      SUBROUTINE TRIHE4(DESC,NE,NOFA,NOFS,LNOFA,
     +                  NBRNOE,NBRINT,NREFS,NREFA,NUMPIN,DECAL,
     +                  NA,TABAR,NP2,CODEAR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : REPORT DES REFERENCES DES POINTS ET DES ARETES
C ---   ( UTILE DANS TRIFRO ET TRIHER)
C
C NREFS  : TABLEAU DES REFERENCES DES POINTS DU CONTOUR.
C NREFA  : TABLEAU DES REFERENCES DES ARETES FRONTALIERES.
C NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER.
C NCOMP  : NOMBRE DE COMPOSANTES CONNEXES DE LA FRONTIERE.
C NTACO  : NOMBRE DE NOEUDS DE CHACUNE DES COMPOSANTES.
C NBRINT : NOMBRE DE POINTS INTERNES FOURNIS.
C NDSDE  : NUMERO DU SOUS-DOMAINE. 
C DECAL  : DECALAGE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P.L. GEORGE  1993
C ......................................................................
      INTEGER NA, NP2, TABAR(2,NA),CODEAR(NP2),NUM(2)
      INTEGER PEAUAS
      EXTERNAL PEAUAS
      INTEGER DESC(*),DECAL,DEBUT,FIN
      INTEGER NOFA(LNOFA),NOFS(LNOFA)
C      INTEGER NTACO(*),NOFA(LNOFA),NOFS(LNOFA),REFC(2,*)
      INTEGER NREFS(*),NREFA(*),NUMPIN(*) 
      INTEGER SOMMET(4),SOMFRO(4)
      INTEGER DEBART(3),FINART(3),DEBARQ(4),FINARQ(4)
      DATA DEBART/ 1, 2, 3/ 
      DATA FINART/ 2, 3, 1/ 
      DATA DEBARQ/ 1, 2, 3, 4/ 
      DATA FINARQ/ 2, 3, 4, 1/ 
C                      
C     ---   INITIALISATION A ZERO :
C  
      DO 1 J = 1,LNOFA
        NOFS(J) = 0
        NOFA(J) = 0
    1 CONTINUE
c      IF (NCOMP .GT. 1) THEN
c         DO 2 J = 1,NCOMP-1
c           NTACO(J+1) = NTACO(J+1) + NTACO(J)
c    2    CONTINUE
c      END IF  
C
C     ---   DEBUT ET FIN D'UNE COMPOSANTE : 
C
c      IF ( NCOMP .NE. 0 ) REFC(1,1) = 1
c      DO 3 J = 1,NCOMP 
c         REFC(2,J) = NTACO(J)
c    3 CONTINUE
c      IF (NCOMP .NE. 1) THEN
c         DO 4 J = 2,NCOMP 
c           REFC(1,J) = NTACO(J-1) + 1 
c    4   CONTINUE
c      END IF
C
C     ---   REFERENCES DES SOMMETS ET DES ARETES :
C      
      IAD    = 1 
      IAREFS = 1
      IAREFA = 1
      DO 9 J = 1,NE 
        NCGE = DESC(IAD)
        IAD = IAD + 2
        SOMMET(1) = DESC(IAD) - DECAL 
        IAD = IAD + 1
        SOMMET(2) = DESC(IAD) - DECAL 
        IAD = IAD + 1
        SOMMET(3) = DESC(IAD) - DECAL 
        IAD = IAD + 1 
        IF ( NCGE .EQ. 4 ) THEN
           SOMMET(4) = DESC(IAD) - DECAL 
           IAD = IAD + 1 
        END IF
        SOMFRO(1) = 0
        SOMFRO(2) = 0
        SOMFRO(3) = 0
        SOMFRO(4) = 0
C
C       ---    REFERENCES DES SOMMETS :
C       -------------------------------
        DO 5 K = 1,NCGE
           IS1 = SOMMET(K) 
           IF ( IS1 .LE. 0 ) GO TO 5
           IF (IS1 .LE. (NBRNOE+NBRINT)) THEN
              IF (IS1 .LE. NBRNOE) THEN
                 NOFS(IAREFS+K-1) = ABS(NREFS(IS1)) 
                 SOMFRO(K)    = 1
              ELSE
C                 ISS1 = IS1 - NBRNOE
C                 NOFS(IAREFS+K-1) = NREFPC(NUMPIN(ISS1))
                 NOFS(IAREFS+K-1) = NREFS(IS1)
              END IF
           END IF 
   5    CONTINUE 
        IAREFS = IAREFS + NCGE
C
C       ---   REFERENCES DES ARETES  :
C       ------------------------------
        DO 6 K=1,NCGE 
           IF ( NCGE .EQ. 3 ) THEN
              K1   = DEBART(K)
              K2   = FINART(K)
           ELSE
              K1   = DEBARQ(K)
              K2   = FINARQ(K)
           END IF
           IEX1 = SOMFRO(K1)
           IEX2 = SOMFRO(K2) 
           IF ((IEX1 .EQ. 1) .AND. (IEX2 .EQ. 1)) THEN  
              IS1  = SOMMET(K1)
              IS2  = SOMMET(K2)
              IDIF = IABS(IS1-IS2)
              NUM(1) = IS1+4
              NUM(2) = IS2+4
cpp              NUM(1) = IS1
cpp              NUM(2) = IS2
              IF ( NUM(1)+ NUM(2) .LE. NP2 ) THEN
                 IADR = PEAUAS(TABAR,NA,CODEAR,NP2,NUM)
                 IF ( IADR .NE. 0 ) NOFA(IAREFA+K-1) = NREFA(IADR)
              END IF
           END IF
 6      CONTINUE 
        IAREFA = IAREFA + NCGE
    9 CONTINUE
      END

