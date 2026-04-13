      SUBROUTINE CLBD1R(M,NFBDCL,MBCL2,MBCL3,BCL4,MUDL,A,B,IMPRE,
     +                  IABCL4,VTG,NDSM,NIVO,NTDL,LBDPDL,NCODST)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: BLOQUER LES D.L DES CONDITIONS AUX LIMITES DU TYPE U(I)=ALPHA
C  ---  LES POINTEURS SUR A ET B SONT PAR D.L
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C MBCL2,3  : TABLEAUX 2,3 DE LA S.D BDCL
C BCL4   : TABLEAU 4 DE LA S.D BDCL (VALEUR A BLOQUER ALPHA)
C MUDL   : POINTEUR SUR LE COEFFICIENT DIAGONAL DE CHAQUE D.L
C A      : MATRICE A DU SYSTEME TOTALEMENT EN M.C
C B      : SECONDS MEMBRES B(NDSM,NTDL)
C IABCL4 : ADRESSE DANS M DU TABLEAU BCL4 (SERT EN LECTURE DE BDCL)
C VTG    : VALEUR INTERVENANT LORS DU BLOCAGE DU D.L
C NIVO   :  0 => CONDITIONS AUX LIMITES SUR A SEULEMENT
C              ET BLOCAGE  A(IA)=VTG
C           1 => CONDITIONS AUX LIMITES SUR B SEULEMENT
C              ET BLOCAGE  B(IB)=VTG*V
C           2 => CONDITIONS AUX LIMITES SUR A ET B
C              ET BLOCAGE  A(IA)=A(IA)*VTG , B(IB)=A(IA)*VTG*V
C           3 => CONDITIONS AUX LIMITES SUR A ET B PAR TRANSFERT DE
C              A(I,J)*V DANS B(J) PUIS A(I,I)=VTG I NO DU D.L BLOQUE
C              A(I,J)=0.  POUR I DIFFERENT DE J, B(I)=V*VTG
C           4 => CONDITIONS AUX LIMITES SUR A SEULEMENT
C              A(I,I)=VTG , A(I,J)=0. POUR J DIFFERENT DE I
C              B N'EST PAS EMPLOYE
C LBDPDL : PLUS GRANDE DIFFERENCE ENTRE 2 D.L D UN MEME ELEMENT
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS SEPTEMBRE 1977
C  ................................................................
      DOUBLE PRECISION V
      DIMENSION MBCL2(*),MBCL3(*),BCL4(*),M(*),MUDL(*),A(*),B(*)
C   6 FORMAT(' %% ERROR CLBD1R : BLOCK TYPE :',I3,' INSTEAD OF 2')      #GB
C1000 FORMAT(' %% ERROR CLBD1R : NTCART = ',I3 , ' IS IMPOSSIBLE ')     #GB
    6 FORMAT(' %% ERREUR CLBD1R : TYPE DE BLOCAGE :',I3,' AU LIEU DE 2')#F
 1000 FORMAT(' %% ERREUR CLBD1R : NTCART = ',I3 , '  IMPOSSIBLE ')      #F

C    
      IMPRIM = IINFO('I')
      NTYB = MBCL2(1)
      IF ( NTYB .NE. 2 ) THEN
         WRITE (IMPRIM,6) NTYB
        CALL ARRET(6) 
      END IF
      NCART = MBCL2(2)
      NOPFI = MBCL2(4)
      IF ( NCART .LE. 0 ) RETURN
C
      IA = 1
      LL = 1
C      IA4=(IABCL4-1)/2    OPTIM
      DO 2 I = 1,NCART
         IF (NOPFI.EQ.1) READ (NFBDCL) LE,L3,(MBCL3(J),J=1,L3),
     +                                    L4,(M(IABCL4-1+J),J=1,L4)
         NTCART = MBCL3(IA)
         V = BCL4(LL)
         NOEUD1 = MBCL3(IA+1)
C
C        AIGUILLAGE SUIVANT LE TYPE DE LA CARTE
C
         IF ( NTCART .EQ. 1 ) THEN
            NOEUD2=NOEUD1
            NOEUD3=1
            ND1=MBCL3(IA+2)
            ND2=ND1
            ND3=1
            L=3
         ELSE IF ( NTCART .EQ. 2 ) THEN
            NOEUD2=MBCL3(IA+2)
            NOEUD3=MBCL3(IA+3)
            ND1=MBCL3(IA+4)
            ND2=ND1
            ND3=1
            L=5
         ELSE IF ( NTCART .EQ. 3 ) THEN
            NOEUD2=NOEUD1
            NOEUD3=1
            ND1=MBCL3(IA+2)
            ND2=MBCL3(IA+3)
            ND3=MBCL3(IA+4)
            L=5
         ELSE IF ( NTCART .EQ. 4 ) THEN
            NOEUD2=MBCL3(IA+2)
            NOEUD3=MBCL3(IA+3)
            ND1=MBCL3(IA+4)
            ND2=MBCL3(IA+5)
            ND3=MBCL3(IA+6)
            L=7
         ELSE
            WRITE(IMPRIM,1000) NTCART
            CALL ARRET(1000) 
         END IF
C
         CALL BLOQ1R(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,V,NIVO,
     +               VTG,IMPRE,NTDL,LBDPDL,NCODST,MUDL,A,NDSM,B,A,B)
C
         IF (NOPFI.EQ.1) GOTO 2
         IA = IA+L
         LL = LL+1
    2 CONTINUE
      IF ( IABS(IMPRE) .LE. 5 ) RETURN
      NLI = NTDL
      IF ( IABS(IMPRE) .LT. 8 ) NLI = MIN(10,NTDL)
      IF (NIVO.NE.1) CALL ECRIA1(1,NLI,NTYB,MUDL,A)
      IF (NIVO.EQ.1 .OR. NIVO.EQ.2 .OR. NIVO.EQ.3)
     +                  CALL ECRIBR(M,NTYB,NDSM,NTDL,B)
      END
