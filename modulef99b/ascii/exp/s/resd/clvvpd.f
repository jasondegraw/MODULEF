      SUBROUTINE CLVVPD(M,MBCL3,BCL4,NCOL,VV,NFBDCL,NCL,NIVO,NIBDCL,
     +                  NTDL,VVAUX,ICO,V,NZBDCL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PRENDRE EN COMPTE LES CONDITIONS AUX LIMITES DE TYPE
C  ---   U(I)=ALPHA(I) SUR LES VECTEURS PROPRES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  M     : SUPER TABLEAU DE TRAVAIL
C  MBCL3,BCL4 : LES 3 IEME ET 4 IEME TABLEAUX DE LA SD BDCL
C  NCOL  : NOMBRE DE COMPOSANTES DES VECTEURS PROPRES
C  VV    : LES VECTEURS PROPRES
C  NFBDCL: NO DU SUPPORT DE LA SD BDCL
C  PARAMETRES DE SORTIE
C  --------------------
C  NCL   : NOMBRE DE DL BLOQUES
C  NIVO  : 1 CALCUL DES VECTEURS PROPRES , 0 SINON
C
C ATTENTION : TOUS LES VECTEURS PROPRES SONT BLOQUES
C DE PLUS UN MODULE DE PRISE EN COMPTE DES CONDITIONS AUX
C LIMITES DOIT AVOIR ETE EXECUTE AUPARAVANT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C  MODIFICATION : AOUT 90
C  ...................................................................
      DOUBLE PRECISION BCL4,VV,VVAUX,V
      DIMENSION M(*),MBCL3(*),BCL4(*),VV(NCOL,*),NZBDCL(3,0:6),
     +          VVAUX(NTDL,NCOL),ICO(*),V(*)
 100  FORMAT(' %% ERREUR CLVVPD : TYPE DES VALEURS DU BLOCAGE :',I3,
     +  ' AU LIEU DE',I3/)
C
      IMPRIM = IINFO('I')
C      IMPRE  = IINFO('BAVARD')   OPTIM
C
      NCL    = 0
C     VERIFICATION DE LA COHERENCE DES TYPES
      IABCL2 = NZBDCL(2,2)
      NTYB   = M(IABCL2)
      NTT    = 5
      IF (NTYB.NE.NTT) THEN
         WRITE (IMPRIM,100) NTYB,NTT
         STOP
      ENDIF
C
      NCART = M(IABCL2+1)
C      NCLRL = M(IABCL2+2)    OPTIM
      NOPFI = M(IABCL2+3)
C
C     TRAITEMENT DES CARTES DE BLOCAGE
C     --------------------------------
C
      IF (NOPFI.NE.0) THEN
         NES    = 3
         NTBDCL = M(NZBDCL(2,0)+31)
         IF (NTBDCL.NE.0) NES = NES+1+NTBDCL
         REWIND NFBDCL
         DO 1 I=1,NES
            READ (NFBDCL)
 1       CONTINUE
      ENDIF
      IA    = 1
      LL    = 1
      ICOMP = 1
      DO 4 I=1,NCART
         IF (NOPFI.EQ.1) READ (NFBDCL) LE,L3,(M(NZBDCL(2,3)-1+J),J=1,
     +                   L3),L4,(M(NZBDCL(2,4)-1+J),J=1,L4)
         NTCART = MBCL3(IA)
         V(I)   = BCL4(LL)
         NOEUD1 = MBCL3(IA+1)
C
C        AIGUILLAGE SUIVANT LE TYPE DE LA CARTE
C        --------------------------------------
C
         IF (NTCART.EQ.1) THEN
            NOEUD2 = NOEUD1
            NOEUD3 = 1
            ND1    = MBCL3(IA+2)
            ND2    = ND1
            ND3    = 1
            L      = 3
         ELSE IF (NTCART.EQ.2) THEN
            NOEUD2 = MBCL3(IA+2)
            NOEUD3 = MBCL3(IA+3)
            ND1    = MBCL3(IA+4)
            ND2    = ND1
            ND3    = 1
            L      = 5
         ELSE IF (NTCART.EQ.3) THEN
            NOEUD2 = NOEUD1
            NOEUD3 = 1
            ND1    = MBCL3(IA+2)
            ND2    = MBCL3(IA+3)
            ND3    = MBCL3(IA+4)
            L      = 5
         ELSE IF (NTCART.EQ.4) THEN
            NOEUD2 = MBCL3(IA+2)
            NOEUD3 = MBCL3(IA+3)
            ND1    = MBCL3(IA+4)
            ND2    = MBCL3(IA+5)
            ND3    = MBCL3(IA+6)
            L      = 7
         ELSE
            STOP
         ENDIF
C
         DO 3 II=NOEUD1,NOEUD2,NOEUD3
            IBB = NDL(II)
            DO 2 J=ND1,ND2,ND3
               NCL = NCL+1
               IF (NIVO.EQ.0) GOTO 3
               IB = IBB+J
               ICO(ICOMP) = IB
               ICOMP = ICOMP+1
 2          CONTINUE
 3       CONTINUE
         IF (NOPFI.NE.1)THEN
            IA=IA+L
            LL=LL+1
         ENDIF
 4    CONTINUE
      DO 6 L=1,NCOL
         LV  = 1
         LCO = 1
         DO 5 K=1,NTDL
            IF (K.EQ.ICO(LCO)) THEN
               VVAUX(K,L) = V(LCO)
               LCO = LCO+1
            ELSE
               VVAUX(K,L) = VV(LV,L)
               LV = LV+1
            ENDIF
 5       CONTINUE
 6    CONTINUE
      END
