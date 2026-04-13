      SUBROUTINE TABVOI(NE,SIMP,NHCOD,HCOD,ARETES,VOIS)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : REMPLIT LE TABLEAU VOIS DES NUMEROS DES ELEMENTS VOISINS DES
C ---   TRIANGLES D'UN MAILLAGE.
C
C IN :
C --
C NE     : NOMBRE DE TRIANGLES DU MAILLAGE.
C SIMP   : TABLEAU DES NUMEROS DES SOMMETS DES TRIANGLES.
C NHCOD  : TAILLE DU TABLEAU HCOD.
C HCOD   : TABLEAU DU CHAINAGE DES ARETES EN HASH-CODING.
C
C OUT :
C ---
C ARETES : TABLEAU DES ARETES DU MAILLAGE.
C VOIS   : TABLEAU DES NUMEROS DES ELEMENTS VOISINS DES TRIANGLES.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................

      INTEGER NE,NHCOD
      INTEGER SIMP(3,NE),HCOD(0:NHCOD-1)
      INTEGER ARETES(0:3*NE-1),VOIS(3,NE)

      EXTERNAL HCODF
      INTEGER HCODF

      INTEGER INIVOI,I,K,L,NUE,NUF,H,P(3),S,MI,MA,IMPRE,IMPRIM
      INTEGER XNUE,XNUF,XH,XP(3),XS,XMI,XMA,XPT
      INTEGER NUST(2,3)
      DATA NUST /2,3, 3,1, 1,2/

      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('IMPRIMANTE')
      INIVOI = - IINFO('GRAND')

C---- INITIALISATION DU CHAINAGE DES ARETES EN HASH-CODING -------------
       
      DO 10 I = 0,NHCOD-1
        HCOD(I) = -NE
10    CONTINUE
              
C---- PREMIER PASSAGE --------------------------------------------------

      DO 40 NUE = 1,NE
C------ VOISINS NON INITIALISES ----------------------------------------
        DO 20 L = 1,3
          VOIS(L,NUE) = INIVOI
20      CONTINUE
        DO 30 NUF = 1,3
          P(1) = SIMP(NUST(1,NUF),NUE) 
          P(2) = SIMP(NUST(2,NUF),NUE) 
          H = HCODF(P,2,NHCOD)
          K = NUF + 3 * (NUE - 1) - 1
          ARETES(K) = HCOD(H)
          HCOD(H) = K
30      CONTINUE
40    CONTINUE
      
C---- SECOND PASSAGE ---------------------------------------------------

      DO 70 NUE = 1,NE
        DO 60 NUF = 1,3
C-------- SI LE VOISIN N'EST PAS INITIALISE ----------------------------
          IF (VOIS(NUF,NUE) .EQ. INIVOI) THEN
            P(1) = SIMP(NUST(1,NUF),NUE) 
            P(2) = SIMP(NUST(2,NUF),NUE) 
            S = P(1) + P(2)
            H = HCODF(P,2,NHCOD)
C---------- MIN ET MAX DES SOMMETS -------------------------------------
            MI = MIN(P(1),P(2))
            MA = MAX(P(1),P(2))
C---------- ON PARCOURT LE CHAINAGE HCOD POUR RECHERCHER UN ELEMENT
C           AYANT UNE ARETE IDENTIQUE A L'ARETE P ----------------------
            XPT = HCOD(H)
50          CONTINUE
            XNUE = XPT / 3 + 1
C---------- SI ON PASSE SUR L'ELEMENT EN COURS, ON SAUTE ---------------
            IF (XNUE .EQ. NUE) THEN
              XPT = ARETES(XPT)
              GOTO 50
C---------- SINON, SI XPT >= 0 -----------------------------------------
            ELSE IF (XPT .GE. 0) THEN
              XNUF = MOD(XPT,3) + 1
              XP(1) = SIMP(NUST(1,XNUF),XNUE) 
              XP(2) = SIMP(NUST(2,XNUF),XNUE) 
              XS = XP(1) + XP(2)
              XH = HCODF(XP,2,NHCOD)
              IF (XH .EQ. H) THEN
                XMI = MIN(XP(1),XP(2))
                XMA = MAX(XP(1),XP(2))
C-------------- SI L'ON A TROUVE LE VOISIN -----------------------------
                IF (XS.EQ.S .AND. XMI.EQ.MI .AND. XMA.EQ.MA) THEN
                  VOIS(NUF,NUE)   = XNUE
                  VOIS(XNUF,XNUE) = NUE
C-------------- SINON, ON PREND L'ELEMENT SUIVANT DANS LE CHAINAGE -----
                ELSE
                  XPT = ARETES(XPT)
                  GOTO 50
                ENDIF
              ELSE
                XPT = ARETES(XPT)
                GOTO 50
              ENDIF
C---------- SINON, PAS DE VOISIN ---------------------------------------
            ELSE
              VOIS(NUF,NUE) = 0
            ENDIF
          ENDIF
60      CONTINUE
        IF (IMPRE .GT. 3) THEN
          IF (MOD(NUE,10000) .EQ. 0) THEN
            WRITE(IMPRIM,*) '(TABVOI) : ELEMENT NO',NUE
          ENDIF
        ENDIF
70    CONTINUE

      END

C-----------------------------------------------------------------------

      INTEGER FUNCTION HCODF(P,N,NHCOD)

      INTEGER N,P(N),NHCOD

      INTEGER I

      HCODF = 0
      DO 80 I = 1,N
        HCODF = HCODF + P(I) 
80    CONTINUE
      HCODF = MOD(HCODF,NHCOD)
      END

