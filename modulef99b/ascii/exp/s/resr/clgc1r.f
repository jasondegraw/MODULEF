      SUBROUTINE CLGC1R(M,MBCL2,MBCL3,BCL4,IABCL4,NFBDCL,VTG,NIVO,
     +                  NTDL,NCODSA,MAT4,MAT5,AMAT6,
     +                  NDSM,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      SP CLGC1R
C                      ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: BLOQUER LES D.L.DES CONDITIONS AUX LIMITES DU TYPE U(I)=ALPHA
C ---- D UNE MATRICE DU TYPE S.D. AMAT (SEULS LES NON ZERO SONT STOCKES)
C      EVENTUELLEMENT DE LA S.D. B ASSOCIEE
C      VERSION SIMPLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER-TABLEAU DE TRAVAIL
C MBCL2  : TABLEAU 2 DE LA S.D.E. BDCL
C MBCL3  : TABLEAU 3 DE LA S.D.E. BDCL (TYPE CARTE,NOEUD...,DL...)
C BCL4   : TABLEAU 4 DE LA S.D.E. BDCL (VALEUR A BLOQUER ALPHA)
C IABCL4 : ADRESSE DANS M DU TABLEAU BCL4 (SERT EN LECTURE DE BDCL)
C NFBDCL : NO DU FICHIER DE LA S.D.E. BDCL (SI 0 => M.C)
C VTG    : VALEUR INTERVENANT LORS DU BLOCAGE DU D.L
C NIVO   : 0 =>CONDITIONS AUX LIMITES SUR A SEULEMENT
C              BLOCAGE  A(I,I) = VTG
C              BLOCAGE  A(I,J) = A(J,I) = 0.
C          #0=>CONDITIONS AUX LIMITES SUR A ET B
C              BLOCAGE B(I) = VTG * V
C              BLOCAGE B(J) = B(J) - A(J,I) * V   POUR I FIXE
C              BLOCAGE  A(I,I) = VTG
C              BLOCAGE  A(I,J) = A(J,I) = 0.
C NTDL   : ORDRE DE LA MATRICE A
C NCODSA : CODE DE STOCKAGE DE A (1 SI SYMETRIQUE,-1 SINON)
C MAT4   : MAT4(1) = 0 . MAT4(I+1) = ADRESSE DU DERNIER COEFFICIENT DE
C                                    LA LIGNE I DANS AMAT6
C MAT5   : MAT5(K) = NO DE LA COLONNE DU COEFFICIENT AMAT6(K)
C AMAT6  : COEFFICIENTS NON NULS DE LA MATRICE ICI SIMPLE PRECISION
C NDSM   : NBRE DE SECONDS MEMBRES
C B      : TABLEAU B(NDSM,NTDL) ICI SIMPLE PRECISION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS   DECEMBRE 1979
C ......................................................................
C
      DIMENSION M(*),MBCL2(*),MBCL3(*),BCL4(*),MAT4(*),MAT5(*),AMAT6(*)
     +         ,B(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    6 FORMAT (1X,130('%')/' ERREUR : DANS CLGC1R TYPE DE BLOCAGE =',
     +  I3,' AU LIEU DE 2'/1X,130('%'))
C
C     NCART  : NBRE DE CARTES DE BLOCAGE DE D.L.
C     TYPE 1 : NOEUD1, NDL1, VALEUR
C     TYPE 2 : NOEUD1,NOEUD2,NOEUD3,NDL1,VALEUR
C     TYPE 3 : NOEUD1,NDL1,NDL2,NDL3,VALEUR
C     TYPE 4 : NOEUD1,NOEUD2,NOEUD3,NDL1,NDL2,NDL3,VALEUR
C     EN FAIT: IL S'AGIT DE BOUCLE DE NOEUD1 A NOEUD2 PAR PAS DE NOEUD3
C     NTYB   : TYPE DES VALEURS DE BLOCAGE
C     NOPFI  : 0 TOUS LES TABLEAUX SONT EN M.C.
C              1 UN TYPE EST LU SUR 1 ENREGISTREMENT DE NFBDCL
C
      NTYB = MBCL2(1)
      IF (NTYB.NE.2 ) GOTO 5
      NCART = MBCL2(2)
      NOPFI = MBCL2(4)
      IF (NCART.LE.0) GOTO 100
C
      IA = 1
      LL = 1
           DO 2 I = 1,NCART
           IF (NOPFI.EQ.1) READ (NFBDCL) LE,L3,(MBCL3(J),J=1,L3),
     +                                      L4,(M(IABCL4-1+J),J=1,L4)
           NTCART = MBCL3(IA)
           V = BCL4(LL)
           NOEUD1 = MBCL3(IA+1)
C
C          AIGUILLAGE SUIVANT LE TYPE DE LA CARTE
C
           GO TO (  7,  8,  9,  3),NTCART
C
C          TYPE 1
C
    7      NOEUD2=NOEUD1
           NOEUD3=1
           ND1=MBCL3(IA+2)
           ND2=ND1
           ND3=1
           L=3
           GO TO   1
C
C          TYPE 2
C
    8      NOEUD2=MBCL3(IA+2)
           NOEUD3=MBCL3(IA+3)
           ND1=MBCL3(IA+4)
           ND2=ND1
           ND3=1
           L=5
           GO TO   1
C
C          TYPE 3
C
    9      NOEUD2=NOEUD1
           NOEUD3=1
           ND1=MBCL3(IA+2)
           ND2=MBCL3(IA+3)
           ND3=MBCL3(IA+4)
           L=5
           GO TO   1
C
C          TYPE 4
C
    3      NOEUD2=MBCL3(IA+2)
           NOEUD3=MBCL3(IA+3)
           ND1=MBCL3(IA+4)
           ND2=MBCL3(IA+5)
           ND3=MBCL3(IA+6)
           L=7
C
    1      CALL BLGC1R(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,V,NIVO,VTG,
     +     NTDL,NCODSA,MAT4,MAT5,AMAT6,NDSM,B)
C
           IF (NOPFI.EQ.1) GOTO 2
           IA = IA+L
           LL = LL+1
    2      CONTINUE
C
  100 RETURN
C
    5 WRITE (IMPRIM,6) NTYB
      STOP
      END
