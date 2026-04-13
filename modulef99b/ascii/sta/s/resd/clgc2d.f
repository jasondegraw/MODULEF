      SUBROUTINE CLGC2D(M,NTDL,NCLRL,NOPFI,NCART,NFBDCL,NIVO,
     +VTG,NCODSA,LIGN,V,VAL,ICO,MBDC5,DBDC6,IABDC6,N4,N5,A,NDSM,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT :
C    ----
C          PRISE EN COMPTE DES CONDITIONS AUX LIMITES EN R. L.
C          CALCUL DE A=TP*A*P SUR ELLE-MEME
C          A STOCKEE SUIVANT AMAT
C          BLOCAGE DE LA R.L. A SA VALEUR FINALE
C          VERSION DOUBLE PRECISION
C
C    PARAMETRES D'ENTREE :
C    --------------------
C                VOIR CLGC2R  BIBLIOTHEQUE RESR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C         PROGRAMMEUR : X.DESROCHES (LABO A.N. PARIS MARS 80)
C ......................................................................
      DOUBLE PRECISION VAL,DBDC6,A,V,B,V2,VV
      DIMENSION VAL(*),ICO(*),MBDC5(*),DBDC6(*),N4(*),N5(*),
     +A(*),LIGN(*),V(*),M(*),B(NDSM,*)
C
      IF(NOPFI.EQ.0.OR.NCART.EQ.0) GO TO 1
C    SAUT DES ENREGISTREMENTS INUTILES
      DO 2 I=1,NCART
      READ(NFBDCL)
    2 CONTINUE
C
    1 LL=1
      LL1=0
C
C   BOUCLE SUR LE NOMBRE DE COND. AUX LIMITES EN R.L.
C
      DO 3 IJ=1,NCLRL
C   LECTURE SUR FICHIER NFBDCL DE (N(I),(NOEUD(J),
C                               NDLI(J),V(J),J=1,N(I))
      IF(NOPFI.EQ.1) READ(NFBDCL) LE,L,(MBDC5(J),J=1,L),
     +                               L,(M(IABDC6-1+J),J=1,L)
      N=MBDC5(LL)
      VV=DBDC6(LL1+1)
C
C   CALCUL DE L'INDICE DANS LA R.L. DU COEF. LE PLUS
C   GRAND EN VALEUR ABSOLUE
C
      DO 5 J=1,N
      DO 6 K=1,N
      IF(DABS(DBDC6(LL1+J+1)).LT.DABS(DBDC6(LL1+K+1))) GOTO 5
    6 CONTINUE
      JN=J
      GO TO 7
    5 CONTINUE
C
C   REMPLISSAGE DES TABLEAUX LIGN ET V
C   ON MET EN DERNIERE POSITION LE NUMERO GLOBAL DU NOEUD
C   AYANT LE PLUS GRAND COEF. V(N) EN VALEUR ABSOLUE
C
    7 LIGN(N)=NDL(MBDC5(LL+2*JN-1))+MBDC5(LL+2*JN)
      V(N)=DBDC6(LL1+JN+1)
      V2=V(N)*V(N)
      II=0
      N1=N-1
      DO 8 J=1,N1
      IF(J.EQ.JN) II=2
      LIGN(J)=NDL(MBDC5(LL+2*J-1+II))+MBDC5(LL+2*J+II)
      V(J)=DBDC6(LL1+J+1+II/2)
    8 CONTINUE
C
C   TABLEAUX ICO ET VAL (DE 1 A L)
C
      J1=N4(LIGN(N))+1
      J2=N4(LIGN(N)+1)-1
      DO 9 J=J1,J2
      II=J-J1+1
      VAL(II)=A(J)
      ICO(II)=N5(J)
    9 CONTINUE
      IF(LIGN(N).EQ.NTDL) GO TO 10
      K1=LIGN(N)+1
      DO 11 K=K1,NTDL
      J1=N4(K)+1
      J2=N4(K+1)-1
      DO 12 J=J1,J2
      IF(N5(J).NE.LIGN(N)) GO TO 12
      II=II+1
      VAL(II)=A(J)
      ICO(II)=K
      GO TO 11
   12 CONTINUE
   11 CONTINUE
C
   10 II=II+1
      VAL(II)=A(N4(LIGN(N)+1))
      ICO(II)=LIGN(N)
      L=II
C
C          CALCUL DE TP*A*P SUR A
C          ---------------------
C
      DO 99 I=1,NTDL
      J1=N4(I)+1
      J2=N4(I+1)
      DO 98 JA=1,N1
      IF(I.EQ.LIGN(JA)) GOTO 13
   98 CONTINUE
      IF(I.EQ.LIGN(N)) GOTO 14
C
C    LA LIGNE I N'EST PAS UN DES D.L. DE LA R.L.
C
      DO 15 J=J1,J2
      K=N5(J)
      DO 16 JA=1,N
      IF(K.EQ.LIGN(JA)) GOTO 17
   16 CONTINUE
C   LE COEFFICIENT N'EST PAS MODIFIE
      GO TO 15
   17 IF(JA.EQ.N) GO TO 18
C
C    FORMULE(3)
C
      DO 19 KK=1,L
      IF(I.NE.ICO(KK)) GOTO 19
      A(J)=A(J)-(V(JA)/V(N))*VAL(KK)
      GOTO 15
   19 CONTINUE
      GO TO 15
C
C   FORMULE (6)
C
   18 A(J)=A(J)/V(N)
   15 CONTINUE
      GO TO 99
C
C   LA LIGNE I EST UN DES D.L. DE LA R.L.
C
   13 DO 20 J=J1,J2
      K=N5(J)
      DO 21 JB=1,N
      IF(K.EQ.LIGN(JB)) GOTO 23
   21 CONTINUE
C
C   FORMULE (1)
C
      DO 22 KK=1,L
      IF(K.NE.ICO(KK)) GOTO 22
      A(J)=A(J)-(V(JA)/V(N))*VAL(KK)
      GO TO 20
   22 CONTINUE
      GO TO 20
C
   23 IF(JB.EQ.N) GO TO 24
C
C   FORMULE (4)
C
      DO 25 KK=1,L
      IF(I.NE.ICO(KK)) GOTO 25
      A(J)=A(J)-(V(JB)/V(N))*VAL(KK)
      GO TO 26
   25 CONTINUE
   26 DO 27 KK=1,L
      IF(K.NE.ICO(KK)) GOTO 27
      A(J)=A(J)-(V(JA)*VAL(KK))/V(N)
      GOTO 28
   27 CONTINUE
   28 A(J)=A(J)+V(JA)*V(JB)*VAL(L)/V2
      GO TO 20
C
C  FORMULE (7)
C
   24 A(J)=A(J)/V(N)-(V(JA)*VAL(L))/V2
   20 CONTINUE
      GOTO 99
C
C   LA LIGNE I EST LE D.L. LIGN(N)
C
   14  DO 29 J=J1,J2
       K=N5(J)
       DO 30 JC=1,N
      IF(K.EQ.LIGN(JC)) GOTO 31
   30 CONTINUE
C
C   FORMULE (2)
C
      A(J)=A(J)/V(N)
      GOTO 29
   31 IF(JC.EQ.N) GOTO 32
C
C   FORMULE (5)
C
      A(J)=A(J)/V(N)-V(JC)*VAL(L)/V2
      GO TO 29
C
C   FORMULE (8)
C
   32 A(J)=A(J)/V2
   29 CONTINUE
   99 CONTINUE
C
C   MODIFICATION DU SECOND MEMBRE : B = TP * B
C
      IF (NIVO .NE. 0)  THEN
         DO 50 JS=1,NDSM
            B(JS,LIGN(N))=B(JS,LIGN(N))/V(N)
            DO 50 JR=1,N1
   50       B(JS,LIGN(JR))=B(JS,LIGN(JR))-B(JS,LIGN(N))*V(JR)
      ENDIF
C
C   BLOCAGE DU NOEUD A LA VALEUR FINALE DE LA R.L.
C
C
      NOEUD1=MBDC5(LL+2*JN-1)
      NOEUD2=NOEUD1
      NOEUD3=1
      ND1=MBDC5(LL+2*JN)
      ND2=ND1
      ND3=1
      CALL BLGC1D(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,
     +VV,NIVO,VTG,NTDL,NCODSA,N4,N5,A,NDSM,B)
C
C    MISE A JOUR POUR LA R.L. SUIVANTE
C
      IF(NOPFI.EQ.1) GO TO 3
      LL=LL+2*N+1
      LL1=LL1+(N+1)
    3 CONTINUE
C
      END
