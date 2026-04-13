      SUBROUTINE CADLAM(CB,DLA,DLG,NCAS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT   : CALCULE LA VALEUR DU VECTEUR LAMBDA ET EVENTUELLEMENT CELLES
C ---     DE SES DERIVEES PREMIERES ET SECONDES EN X ET Y AU POINT DE
C         COORDONNEES BARYCENTRIQUES (CB(1),CB(2),CB(3)).
C         POUR [ LAMBDA ] ARGYRIS CF. 1.5.2 BERNADOU RAPPORT INRIA 301
C         POUR [ LAMBDA ] GANEV CF. BERNADOU RAPPORT A PARAITRE.
C   (ARGYRIS COQUE ET PLAQUE)
C   (GANEV   COQUE)
C PARAMETRES D ENTREE  :
C -------------------
C  CB   : TABLEAU DES 3 COORDONNEES BARYCENTRIQUES             ARGYRIS
C  NCAS = 1 CALCUL DU VECTEUR LAMBDA(21) = DL(.,1)             ARGYRIS
C  NCAS = 2 CALCUL DE [ LAMBDA ; DX-LAMBDA ; DY-LAMBDA ]       ARGYRIS
C  NCAS = 3 CALCUL DE [ DXX-LAMBDA ; DXY-LAMBDA ; DYY-LAMBDA ] ARGYRIS
C  NCAS = 4 CALCUL [ LAMBDA ; DX ; DY ; DXX ; DXY ; DYY ]      ARGYRIS
C  NCAS = 5 CALCUL [ LAMBDA ; DX ; DY ; DXX ; DXY ; DYY ]      ARGYRIS
C         + CALCUL [ LAMBDA ; DX ; DY ]                      + GANEV
C  NCAS = 6 CALCUL [ LAMBDA(21,1) ]                            ARGYRIS
C         + CALCUL [ LAMBDA(15,1) ]                          + GANEV
C PARAMETRES DE SORTIE  :
C --------------------
C  [ DLA ] : MATRICE DLA(21,K) CONTIENT LES VALEURS DU VECTEUR LAMBDA-
C      21*K  ARGYRIS ET(OU) DE SES DERIVEES SUIVANT NCAS .
C  [ DLG ] : MATRICE DLG(15,L) CONTIENT LES VALEURS DU VECTEUR LAMBDA-
C      15*L  GANEV ET EVENTUELLEMENT DE SES DERIVEES 1-ERES DX DY .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGAMMEUR  : A. HASSIM INRIA SEPTEMBRE 1982
C ....................................................................
      DIMENSION IARG(21),IGAN(15)
      DOUBLE PRECISION CB(3),DLA(21,*),DLG(15,*),D1,D2,D3,D11,D22,D33,
     +           D12,D13,D23,BG,GLA(3,6),GLG(3,5),DELTA,DELTA2,SIGN(3)
      COMMON/THELA0/NW1(12),DELTA,BG(2,3),NW2(998)
      DATA IARG/50,05,00,40,41,14,04,01,10,30,32,23,03,02,20,31,
     +         13,11,12,21,22 /
      DATA IGAN/40,4,00,30,31,13,03,01,10,02,20,22,21,12,11 /
      DATA SIGN/ 1.D0 , -1.D0 , 1.D0 /
      DELTA2 = 1.D0 / (DELTA * DELTA)
C
C  ARGYRIS
C  -------
C    PUISSANCES DE 0 A 5 DES COORDONNEES BARYCENTRIQUES CB(I)
      DO 1 L    = 1,3
      GLA(L,1)   = 1.D0
        DO 2 J  = 2,6
          JM1     = J-1
          GLA(L,J) = GLA(L,JM1)*CB(L)
    2   CONTINUE
    1 CONTINUE
C    CALCUL DE LAMBDA ET (OU) DE SES DERIVEES.
      DO 3  L  = 1,21
          IND  = 0
          I0   = IARG(L)
          I1   = (I0/10)+1
          I2   = MOD(I0,10)+1
          I3   = 8-(I1+I2)
          I1M1 = MAX0(1,I1 - 1)
          I2M1 = MAX0(1,I2 - 1)
          I3M1 = MAX0(1,I3 - 1)
      IF(NCAS.EQ.3) GO TO 10
C -> NCAS = 1,2,4,5,6 CALCUL DE LAMBDA (CF. FIG. 1.5.2 R. 301 BERNADOU)
      IND  = IND + 1
      DLA(L,IND) = GLA(1,I1)*GLA(2,I2)*GLA(3,I3)
      IF(NCAS.EQ.1 .OR. NCAS.EQ.6) GO TO 3
C -> NCAS = 2,4,5  CALCUL DE DX-LAMBDA ET DY-LAMBDA (CF. M.B. 1.6.3)
         D1   = DBLE( (I1-1) ) * GLA(1,I1M1) * GLA(2,I2) * GLA(3,I3)
         D2   = DBLE( (I2-1) ) * GLA(1,I1) * GLA(2,I2M1) * GLA(3,I3)
         D3   = DBLE( (I3-1) ) * GLA(1,I1) * GLA(2,I2) * GLA(3,I3M1)
      DLA(L,IND+1) = (-BG(2,1)*D1 - BG(2,2)*D2 - BG(2,3)*D3) / DELTA
      DLA(L,IND+2) = ( BG(1,1)*D1 + BG(1,2)*D2 + BG(1,3)*D3) / DELTA
      IND  = IND + 2
      IF(NCAS.EQ.2) GO TO 3
   10 CONTINUE
C -> NCAS = 3,4,5  CALCUL DES DERIVEES DXX , DXY , DYY DE LAMBDA.
      I1M2 = MAX0(1,I1-2)
      I2M2 = MAX0(1,I2-2)
      I3M2 = MAX0(1,I3-2)
      D11  = (I1-1) * (I1-2) * GLA(1,I1M2) * GLA(2,I2) * GLA(3,I3)
      D22  = (I2-1) * (I2-2) * GLA(1,I1) * GLA(2,I2M2) * GLA(3,I3)
      D33  = (I3-1) * (I3-2) * GLA(1,I1) * GLA(2,I2) * GLA(3,I3M2)
      D12  = (I1-1) * (I2-1) * GLA(1,I1M1) * GLA(2,I2M1) * GLA(3,I3)
      D13  = (I1-1) * (I3-1) * GLA(1,I1M1) * GLA(2,I2) * GLA(3,I3M1)
      D23  = (I2-1) * (I3-1) * GLA(1,I1) * GLA(2,I2M1) * GLA(3,I3M1)
          DO 4 J       = 4 , 6
            IND        = IND + 1
            M          = 2-(J/6)
            N          = 2-(J/5)
            DLA(L,IND) = SIGN(J-3) * DELTA2 * ( BG(M,1)*BG(N,1) * D11
     +                 +                        BG(M,2)*BG(N,2) * D22
     +                 +                        BG(M,3)*BG(N,3) * D33
     +                 +     (BG(M,1)*BG(N,2)+BG(M,2)*BG(N,1))  * D12
     +                 +     (BG(M,2)*BG(N,3)+BG(M,3)*BG(N,2))  * D23
     +                 +  (BG(M,3)*BG(N,1)+BG(M,1)*BG(N,3))  *  D13 )
    4     CONTINUE
    3 CONTINUE
      IF(NCAS .GE. 5) THEN
C
C  GANEV
C  -----
C    PUISSANCES DE 0 A 4 DES COORDONNEES BARYCENTRIQUES CB(I)
      DO 6 L    = 1,3
      GLG(L,1)  = 1.D0
        DO 5 J  = 2,5
          JM1   = J-1
          GLG(L,J) = GLG(L,JM1) * CB(L)
    5   CONTINUE
    6 CONTINUE
C    CALCUL DE LAMBDA ET (OU) DE SES DERIVEES 1-ERES.
      DO 7  L  = 1,15
          I0   = IGAN(L)
          I1   = (I0/10)+1
          I2   = MOD(I0,10)+1
          I3   = 7-(I1+I2)
      DLG(L,1) = GLG(1,I1) * GLG(2,I2) * GLG(3,I3)
      IF(NCAS .EQ. 6) GO TO 7
          I1M1 = MAX0(1,I1 - 1)
          I2M1 = MAX0(1,I2 - 1)
          I3M1 = MAX0(1,I3 - 1)
         D1    = DBLE( (I1-1) ) * GLG(1,I1M1) * GLG(2,I2) * GLG(3,I3)
         D2    = DBLE( (I2-1) ) * GLG(1,I1) * GLG(2,I2M1) * GLG(3,I3)
         D3    = DBLE( (I3-1) ) * GLG(1,I1) * GLG(2,I2) * GLG(3,I3M1)
       DLG(L,2) = (-BG(2,1)*D1 - BG(2,2)*D2 - BG(2,3)*D3) / DELTA
       DLG(L,3) = ( BG(1,1)*D1 + BG(1,2)*D2 + BG(1,3)*D3) / DELTA
    7 CONTINUE
      END IF
      END
