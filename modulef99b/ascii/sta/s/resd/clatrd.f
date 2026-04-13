      SUBROUTINE CLATRD(M,A,B,MBCL3,BCL4,NFBDCL,ND,VTG,NDSM,NP,NIVO,
     +  NZBDCL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : PRENDRE EN COMPTE LES CONDITION AUX LIMITES D'UNE MATRICE ATRI
C ----  LORSQUE :
C  LE STOCKAGE DE A EST MODE SYMETRIQUE EN MEMOIRE CENTRALE
C  LE STOCKAGE DE B EST TOTALEMENT EN MEMOIRE CENTRALE (UN SEUL SEGMENT)
C                    VERSION DOUBLE PRECISION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C M    : SUPER TABLEAU DE TRAVAIL
C B    : SECONDS MEMBRES B(NDSM,NDL(NP+1)
C MBCL3,BCL4 : TABLEAUX DE LA S.D BDCL
C NFBDCL INDICATEUR DE SUPPORT DE LA S.D.E BDCL
C ND>0 : NOMBRE DES D.L. DE TOUS LES NOEUDS
C   =0 : CE NOMBRE N'EST PAS CONSTANT EN TOUS LES NOEUDS
C VTG  : VALEUR DE MULTIPLICATION POUR LE BLOCAGE
C NDSM : NOMBRE DE SECONDS MEMBRES
C NP   : NOMBRE TOTAL DE NOEUDS DU MAILLAGE
C NIVO : C.F MODULE CLATRI
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C   MODIFICATION : AOUT 90 +
C ......................................................................
      DOUBLE PRECISION V,A,B,BCL4
      DIMENSION M(*),A(*),B(*),MBCL3(*),BCL4(*),NZBDCL(3,0:6)
 100  FORMAT('  %% ERREUR CLATRD  : TYPE DES VALEURS DU BLOCAGE :',I3,
     +       ' AU LIEU DE 5'/)
C
      IMPRIM = IINFO('I')
C      IMPRE  = IINFO('BAVARD')       OPTIM
C
C NCART NOMBRE DE CARTES DE BLOCAGES DES C.L. DE TYPE 1 A 4
C TYPE 1: NOEUD 1,NDL1, VALEUR
C TYPE 2: NOEUD1,NOEUD2,NOEUD3,NDL1,VALEUR
C TYPE 3: NOEUD1,NDL1,NDL2,NDL3,VALEUR
C TYPE 4: NOEUD1,NOEUD2,NOEUD3,NDL1,NDL2,NDL3,VALEUR
C NOEUD1,NOEUD2,NOEUD3 SIGNIFIE DU NOEUD1 AU NOEUD2 PAR PAS DE NOEUD3
C IDEM POUR NDL
C
C      NP1 = NP+1    OPTIM
C
C     NUMERO DU TYPE DES COEFFICIENTS DE BLOCAGE ET DES REELS
C     VERIFICATION DE LA COHERENCE DES TYPES
C     --------------------------------------
      IABCL2 = NZBDCL(2,2)
      NTYB   = M(IABCL2)
      IF (NTYB.NE.5) THEN
         WRITE (IMPRIM,100) NTYB
         STOP
      ENDIF
      NCART = M(IABCL2+1)
C      NCLRL = M(IABCL2+2)    OPTIM
      NOPFI = M(IABCL2+3)
C
C     TRAITEMENT DES CARTES DE BLOCAGE
C     DE TYPE 1 A 4 : U(I) =BCL4(I)
C
      IA = 1
      LL = 1
      DO 1 I=1,NCART
         IF (NOPFI.EQ.1) READ(NFBDCL) LE,L3,(M(NZBDCL(2,3)-1+J),
     +                   J=1,L3),L4,(M(NZBDCL(2,4)-1+J),J=1,L4)
C
C        M(IABCL3-1+J) CORRESPOND A MBCL3(J)
C        M(IABCL4-1+J) EQUIVAUT A BCL4(J/LONREE)
C
         NTCART = MBCL3(IA)
         V      = BCL4(LL)
         NOEUD1 = MBCL3(IA+1)
C
C        AIGUILLAGE SUIVANT LE TYPE DE LA CARTE
C        --------------------------------------
C
C        TYPE 1
C
         IF (NTCART.EQ.1) THEN
            NOEUD2 = NOEUD1
            NOEUD3 = 1
            ND1    = MBCL3(IA+2)
            ND2    = ND1
            ND3    = 1
            L      = 3
         ELSE IF (NTCART.EQ.2) THEN
C
C        TYPE 2
C
            NOEUD2 = MBCL3(IA+2)
            NOEUD3 = MBCL3(IA+3)
            ND1    = MBCL3(IA+4)
            ND2    = ND1
            ND3    = 1
            L      = 5
         ELSE IF (NTCART.EQ.3) THEN
C
C        TYPE 3
C
            NOEUD2 = NOEUD1
            NOEUD3 = 1
            ND1    = MBCL3(IA+2)
            ND2    = MBCL3(IA+3)
            ND3    = MBCL3(IA+4)
            L      = 5
         ELSE IF (NTCART.EQ.4) THEN
C
C        TYPE 4
C
            NOEUD2 = MBCL3(IA+2)
            NOEUD3 = MBCL3(IA+3)
            ND1    = MBCL3(IA+4)
            ND2    = MBCL3(IA+5)
            ND3    = MBCL3(IA+6)
            L      = 7
         ENDIF
C
         CALL BLOATD(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,V,A,B,VTG,NDSM,
     +               NIVO,NP)
         IF (NOPFI.NE.1) THEN
            IA = IA+L
            LL = LL+1
         ENDIF
 1    CONTINUE
      END
