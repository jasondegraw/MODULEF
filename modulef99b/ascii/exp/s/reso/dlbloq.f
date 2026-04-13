      SUBROUTINE DLBLOQ(M,NFNDL1,ND,NOE,NFBDCL,NIBDCL,NNOBL,IANOBL,
     +                  LNOBL,NVABL,IAVABL,LVABL,NZBDCL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : STOCKER DANS LE TABLEAU DE NOM NNOBL LES NUMEROS DES D.L
C  ---   A BLOQUER . DANS NVABL LES VALEURS DE BLOCAGES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C NNOBL  : NOM DU TABLEAU DES D.L A BLOQUER (CHARACTER*4)
C NVABL  : NOM DU TABLEAU DES VALEURS DES D.L A BLOQUER (CHARACTER*4)
C PARAMETRES DE RESULTATS :
C -----------------------
C IANOBL : ADRESSE DU TABLEAU NNOBL
C LNOBL  : NBRE DE MOTS DU TABLEAU NNOBL OU NBRE DE D.L BLOQUES
C IAVABL : ADRESSE DU TABLEAU NVABL
C LVABL  : NBRE DE MOTS DU TABLEAU NVABL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS FEVRIER 1978
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C  ...................................................................
      CHARACTER*4 NNOBL,NVABL
      DOUBLE PRECISION D,V
      DIMENSION M(*),NZBDCL(3,0:6),IX(2)
      EQUIVALENCE (IX(1),V,R)
C
C100  FORMAT(' ** WARNING DLBLOQ :  S.D BDCL EMPTY')                    #GB
C110  FORMAT(/' ARRAY ',A4,' NUMBER F.D. TO CONSTRAINT '/               #GB
C    +        ' ARRAY ',A4,' PRESCRIBED VALUES'//)                      #GB
C120  FORMAT(' F.D. : ',I6,' TO CONSTRAINT TO THE VALUE : ',G17.7)      #GB
C130  FORMAT(' %% ERROR DLBLOQ : SUPER-ARRAY TOO SMALL')                #GB
C
 100  FORMAT(' ** WARNING DLBLOQ :  S.D BDCL VIDE')                     #F
 110  FORMAT(/' TABLEAU ',A4,' DES NUMERO DES D.L A BLOQUER '/          #F
     +        ' TABLEAU ',A4,' DES VALEURS DE BLOCAGE'//)               #F
 120  FORMAT(' D.L : ',I6,' A BLOQUER A LA VALEUR : ',G17.7)            #F
 130  FORMAT(' %% ERREUR DLBLOQ : SUPER-TABLEAU TROP PETIT')            #F
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
C
C     ---   RESTAURATION DES S.D.E BDCL ET NDL1   ---
C
      ND1 = LRNDL1(NOE+1,M,ND,NOE+1,NFNDL1)
C
      IABDC2 = NZBDCL(2,2)
      NTYB   = M(IABDC2)
      CALL TYPMOT(NTYB,NBREMO)
      NCART  = M(IABDC2+1)
      NCLRL  = M(IABDC2+2)
      NOPFI  = M(IABDC2+3)
C
      IF (NCART+NCLRL.LE.0) WRITE (IMPRIM,100)
      IANOBL = 0
      IAVABL = 0
      CALL MAXTAM(M,IANOBL,LONG)
      LONG = LONG/2 - 10
      CALL READRE(1,NNOBL,IANOBL,LONG,M,NRET)
      CALL READRE(NTYB,NVABL,IAVABL,LONG,M,NRET)
      LVABL = 0
      LNOBL = 0
      IF (NCART.GT.0) THEN
C
         IA = NZBDCL(2,3)
         LL = 1
         DO 2 I=1,NCART
            IF (NOPFI.EQ.1) READ (NFBDCL) LE,L3,(M(NZBDCL(2,3)-1+J),
     +                       J=1,L3),L4,(M(NZBDCL(2,4)-1+J),J=1,L4)
            NTCART = M(IA)
            NOEUD1 = M(IA+1)
C
C           AIGUILLAGE SUIVANT LE TYPE DE LA CARTE
C           --------------------------------------
C
            IF (NTCART.EQ.1) THEN
               NOEUD2 = NOEUD1
               NOEUD3 = 1
               ND1    = M(IA+2)
               ND2    = ND1
               ND3    = 1
               L      = 3
            ELSE IF (NTCART.EQ.2) THEN
               NOEUD2 = M(IA+2)
               NOEUD3 = M(IA+3)
               ND1    = M(IA+4)
               ND2    = ND1
               ND3    = 1
               L      = 5
            ELSE IF (NTCART.EQ.3) THEN
               NOEUD2 = NOEUD1
               NOEUD3 = 1
               ND1    = M(IA+2)
               ND2    = M(IA+3)
               ND3    = M(IA+4)
               L      = 5
            ELSE IF (NTCART.EQ.4) THEN
               NOEUD2 = M(IA+2)
               NOEUD3 = M(IA+3)
               ND1    = M(IA+4)
               ND2    = M(IA+5)
               ND3    = M(IA+6)
               L      = 7
            ELSE
               STOP
            ENDIF
C
            DO 1 NO=NOEUD1,NOEUD2,NOEUD3
               DO 1 N=ND1,ND2,ND3
                  LNOBL = LNOBL+1
                  IF (LNOBL.GT.LONG) GOTO 1040
                  M(IANOBL-1+LNOBL) = NDL(NO)+N
                  DO 1 NM=1,NBREMO
                     M(IAVABL-1+(LNOBL-1)*NBREMO+NM) =
     +                    M(NZBDCL(2,4)-1+(LL-1)*NBREMO+NM)
 1          CONTINUE
C
            IF (NOPFI.NE.1) THEN
               IA = IA + L
               LL = LL + 1
            ENDIF
 2       CONTINUE
      ENDIF
      IF (NCLRL.LE.0) THEN
         LL  = NZBDCL(2,5)
         LL1 = 1
         DO 6 II=1,NCLRL
            IF (NOPFI.EQ.1) READ(NFBDCL) LE,L,(M(NZBDCL(2,5)-1+I),I=1,
     +                                  L),L,(M(NZBDCL(2,6)-1+I),I=1,L)
            N   = M(LL)
            LL1 = LL1 + 1
            D   = 0.D0
            DO 4 J=1,N
C              BCL6(LL1) EST MIS DANS V
               DO 3 ND1=1,NBREMO
                  IX(ND1) = M(NZBDCL(2,6)-1+(LL1+J-2)*NBREMO+ND1)
 3             CONTINUE
               IF (ABS(V).GT.D) THEN
                  D = ABS(V)
                  L = J
               ENDIF
 4          CONTINUE
            LNOBL = LNOBL + 1
            IF (LNOBL.GT.LONG) GOTO 1040
            ND1 = M(LL+2*L-1)
            M(IANOBL-1+LNOBL) = NDL(ND1)+M(LL+2*L)
            DO 5 NM=1,NBREMO
               M(IAVABL-1+(LNOBL-1)*NBREMO+NM) =
     +            M(NZBDCL(2,6)-1+(LL1-2)*NBREMO+NM)
 5          CONTINUE
C
C           MISE A JOUR  POUR LA R.L SUIVANTE
C
            IF (NOPFI.NE.1) THEN
               LL  = LL+2*N+1
               LL1 = LL1+N
            ENDIF
 6       CONTINUE
      ENDIF
C
C     TRI DES D.L PAR ORDRE CROISSANT . TRI BUBBLE AMELIORE
C
 1020 K   = LNOBL
 1030 IA  = IANOBL-1
      IA1 = IAVABL-1
      K1  = K-1
      K   = 1
      DO 7 I=1,K1
         IA  = IA+1
         IA1 = IA1+1
         IF (M(IA).GT.M(IA+1)) THEN
            K        = I
            MM       = M(IA)
            M(IA)    = M(IA+1)
            M(IA+1)  = MM
            MM       = M(IA1)
            M(IA1)   = M(IA1+1)
            M(IA1+1) = MM
            IF (NBREMO.NE.1) THEN
               IA1      = IA1+1
               MM       = M(IA1)
               M(IA1)   = M(IA1+1)
               M(IA1+1 )= MM
            ENDIF
         ENDIF
 7    CONTINUE
      IF (K.GT.1) GOTO 1030
C
C---READRE AUX BONNES DIMENSIONS AVEC REPOSITIONNEMENT POUR ECONOMISER 
C   DE LA PLACE
      CALL READRE(1,NNOBL,IANOBL,LNOBL,M,N)
      LVABL = LNOBL * NBREMO
      CALL READRE(NTYB,NVABL,IAVABL,LVABL,M,N)

      IANB1 = 0
      CALL READRE(1,':NB1',IANB1,LNOBL,M,N)
      IF (IANB1.LT.IANOBL) THEN
         CALL TRTATA(M(IANOBL),M(IANB1),LNOBL)
         CALL TUER(NNOBL,M)
         CALL RENOMM(':NB1',NNOBL,IANOBL,LNOBL,M)
      ELSE
         CALL TUER(':NB1',M)
      END IF
      
      IANB1 = 0
      CALL READRE(NTYB,':NB1',IANB1,LVABL,M,N)
      IF (IANB1.LT.IANOBL) THEN
         CALL TRTATA(M(IAVABL),M(IANB1),LVABL)
         CALL TUER(NVABL,M)
         CALL RENOMM(':NB1',NVABL,IAVABL,LVABL,M)
      ELSE
         CALL TUER(':NB1',M)
      END IF

C
C     ------  IMPRESSIONS  ------
C
      IF (IABS(IMPRE).LT.8) RETURN
      WRITE (IMPRIM,110) NNOBL,NVABL
      DO 9 I=1,LNOBL
         IF (NBREMO.EQ.1) THEN
C           R EN EQUIVALENCE AVEC IX(1)
            IX(1) = M(IAVABL-1+I)
            WRITE (IMPRIM,120) M(IANOBL-1+I),R
         ELSE
C           D EN EQUIVALENCE AVEC IX(1:2)
            DO 8 J=1,NBREMO
               IX(J) = M(IAVABL-1+(I-1)*NBREMO+J)
 8          CONTINUE
            WRITE (IMPRIM,120) M(IANOBL-1+I),V
         ENDIF
 9    CONTINUE
      RETURN
C
 1040 WRITE (IMPRIM,130)
      STOP
      END
