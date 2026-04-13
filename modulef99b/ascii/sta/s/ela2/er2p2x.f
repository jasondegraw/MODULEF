      SUBROUTINE ER2P2X(NOTEL,X,Y,SUR,LLSUR,NDSDE,AE,LVECT,IJT,
     &        XAR,YAR,DELTA,ES,E,XX,YY,FDEDF)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT : CALCUL DE LA MATRICE ELEMENTAIRE ELASTIQUE DE RAIDEUR
C    ---   INTERPOLATION LAGRANGE DEGRE 2 SUR UN TRIANGLE DROIT
C    PARAMETRES : VOIR BROCHURE 95 OU PROGRAMME DE DOC ERXDOC
C    ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :     A.PERRONNET . LAN189 . PL GEORGE . INRIA .
C                    P. PATE                SIMULOG 1992
C  ....................................................................
C PARAMETRES D ENTREE :
C ---------------------
C  NOTEL,X,Y,SUR,LLSUR,NDSDE,AE,LVECT,IJT,
C  IJT      : TABLEAU PERMETTANT LE PASSAGE A UN RANGEMENT PAR BLOC
C
C TABLEAUX DE TRAVAIL :
C ---------------------
C  XAR, YAR : 
C  DELTA    :
C  XX,YY,ZZ :
C  C        : MATRICE D'ELASTICITE EN 2D
C  FDEDF    : PRODUIT TRANSPOSE(F) TRANSPOSE(D) E D F
C
C PARAMETRES DE SORTIE :
C ----------------------
C  AE       : MATRICE ELEMENTAIRE DE RIGIDITE
C
      INTEGER NOTEL(LVECT,*)
      REAL X(LVECT,*),Y(LVECT,*),XX,YY
      DOUBLE PRECISION SUR(LLSUR,LVECT),AE(LVECT,*),XAR,YAR,DELTA,E,ES,
     +                 FDEDF,H1(6,6),H2(6,6),H3(6,6),H4(6,6)
      DIMENSION XAR(LVECT,3),YAR(LVECT,3),DELTA(LVECT),XX(LVECT),
     +       YY(LVECT),E(6,LVECT),ES(6,LVECT),FDEDF(LVECT,4),
     +       IJT(12),IBLT(3),JBLT(3),IP(3),IB1(3),IB2(3),
     +       IB3(3),IB4(3)
C
      COMMON/THELA0/IN1,INDICS,INDICE,IN4,MWW(1020)
      DATA IBLT/ 0, 0, 6/
      DATA JBLT/ 0, 6, 6/ 
      DATA IP/ 2, 3, 1/
      DATA IB1/ 1, 4, 6/
      DATA IB2/ 4, 6, 5/
      DATA IB3/ 4, 2, 5/
      DATA IB4/ 6, 5, 3/
      DATA H1/ 0.5D0, 0.16666666666666666667D0, 0.D0,
     +     -0.66666666666666666667D0, 2*0.D0, 0.16666666666666666667D0,
     +      0.5D0, 0.D0, -0.66666666666666666667D0, 8*0.D0,
     +      2*-0.66666666666666666667D0, 0.D0, 1.33333333333333333333D0,
     +      6*0.D0, 1.33333333333333333333D0, -1.33333333333333333333D0,
     +      4*0.D0, -1.33333333333333333333D0,1.33333333333333333333D0/
      DATA H2/ 0.5D0, 0.D0, 0.16666666666666666667D0, 2*0.D0,
     +     -0.66666666666666666667D0,  0.16666666666666666667D0,
     +      0.D0,-0.16666666666666666667D0,-0.66666666666666666667D0,
     +      0.66666666666666666667D0, 7*0.D0,-0.66666666666666666667D0,
     +      2*0.D0,0.66666666666666666667D0, -0.66666666666666666667D0,
     +      0.66666666666666666667D0, 2*0.D0, 0.66666666666666666667D0,
     +     -0.66666666666666666667D0, 0.66666666666666666667D0,
     +     -0.66666666666666666667D0, 2*0.D0,-0.66666666666666666667D0,
     +      0.66666666666666666667D0, -0.66666666666666666667D0,
     +      0.66666666666666666667D0/
      DATA H3/ 0.5D0, 0.16666666666666666667D0, 0.D0,
     +     -0.66666666666666666667D0, 8*0.D0, 0.16666666666666666667D0,
     +     -0.16666666666666666667D0, 2*0.D0,0.66666666666666666667D0,
     +     -0.66666666666666666667D0, 0.D0,-0.66666666666666666667D0,
     +      0.D0, 0.66666666666666666667D0,-0.66666666666666666667D0,
     +      0.66666666666666666667D0,  0.D0, 0.66666666666666666667D0,
     +      0.D0, -0.66666666666666666667D0, 0.66666666666666666667D0,
     +     -0.66666666666666666667D0, -0.66666666666666666667D0, 2*0.D0,
     +      0.66666666666666666667D0, -0.66666666666666666667D0,
     +      0.66666666666666666667D0/
      DATA H4/ 0.5D0, 0.D0, 0.16666666666666666667D0, 2*0.D0,
     +     -0.66666666666666666667D0,  6*0.D0, 0.16666666666666666667D0,
     +      0.D0, 0.5D0, 2*0.D0, -0.66666666666666666667D0, 3*0.D0,
     +      1.33333333333333333333D0, -1.33333333333333333333D0,
     +      4*0.D0, -1.33333333333333333333D0, 1.33333333333333333333D0,
     +      0.D0, -0.66666666666666666667D0, 0.D0,
     +     -0.66666666666666666667D0, 2*0.D0, 1.33333333333333333333D0/
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)  
C
      IF (INDICS .NE. 1) THEN
         DO 1 I = 1, 3
         DO 1 LV = 1, LVECT
            XAR (LV,I) = DBLE(X(LV,IP(I))) - DBLE(X(LV,I)) 
            YAR (LV,I) = DBLE(Y(LV,IP(I))) - DBLE(Y(LV,I))
    1    CONTINUE
         DO 3 LV = 1, LVECT
            DELTA(LV) = XAR(LV,3)*YAR(LV,1) - XAR(LV,1)*YAR(LV,3) 
 3       CONTINUE
         INDICS = 1
      ENDIF
C
      IF (INDICE .NE. 1) THEN
         MOTEL = NOTEL(1,1)
         IF ( MOTEL .GT. 0 ) THEN
            MOTEL= MOD(MOTEL,20)
            IF ( MOTEL .GE. 3 ) MOTEL = MOTEL - 2
         END IF
         LOPT = MOTEL
         IF ( ABS(NOTEL(1,1)) .GE. 20 ) THEN 
            DO 12 LV = 1, LVECT
               XX(LV) =  ( X(LV,1) + X(LV,2) + X(LV,3) ) / 3.
               YY(LV) =  ( Y(LV,1) + Y(LV,2) + Y(LV,3) ) / 3.
   12          CONTINUE
            NCOMP = 6
            LVAL1  = 1
            NPI = 1
            CALL SPUVEL('ELAS',NDSDE,XX,YY,N,LVAL1,NCOMP,LVECT,SUR,NPI)
         ENDIF
         CALL EN2ELA(LOPT,SUR,E,LVECT)
         CALL TRTATA(E,ES,6*NBREMO*LVECT)
         INDICE = 1
      ENDIF
C
      DO 14 LV = 1, LVECT
         DO 14 J=1,6
            E(J,LV) = ES(J,LV) / DELTA(LV)
   14 CONTINUE
C
C  -----      COEFFICIENT DE LA MATRICE ELEMENTAIRE     -----
C
      DO 30 IB =1, 3
         IF ( NOTEL(1,1) .LE. 0 ) THEN
C
C      CAS ANISOTROPE 
C
         DO 21  LV = 1, LVECT
              FDEDF(LV,1) = E(IB1(IB),LV)*YAR(LV,3)*YAR(LV,3)   
     +          + E(IB4(IB),LV) * XAR(LV,3) * XAR(LV,3)
     +          - (E(IB2(IB),LV)+E(IB3(IB),LV)) * XAR(LV,3) * YAR(LV,3)
              FDEDF(LV,2) = E(IB1(IB),LV) * YAR(LV,1) * YAR(LV,3)  
     +          + E(IB4(IB),LV) * XAR(LV,1) * XAR(LV,3)
     +          - E(IB2(IB),LV) * XAR(LV,1) * YAR(LV,3)  
     +          - E(IB3(IB),LV) * XAR(LV,3) * YAR(LV,1)
              FDEDF(LV,3) = E(IB1(IB),LV) * YAR(LV,1) * YAR(LV,3)  
     +          + E(IB4(IB),LV) * XAR(LV,1) * XAR(LV,3)
     +          - E(IB3(IB),LV) * XAR(LV,1) * YAR(LV,3)  
     +          - E(IB2(IB),LV) * XAR(LV,3) * YAR(LV,1)
              FDEDF(LV,4) =   E(IB4(IB),LV) * XAR(LV,1) * XAR(LV,1)  
     +          + E(IB1(IB),LV) * YAR(LV,1) * YAR(LV,1)
     +          - (E(IB2(IB),LV)+E(IB3(IB),LV)) * XAR(LV,1) * YAR(LV,1)
   21      CONTINUE
         ELSE
C      CAS ISOTROPE 
C
           IF (IB .EQ. 2) THEN
              DO 24  LV = 1, LVECT
               FDEDF(LV,1) = - (E(2,LV)+E(6,LV))* XAR(LV,3) * YAR(LV,3)
               FDEDF(LV,2) = - E(6,LV) * XAR(LV,1) * YAR(LV,3)  
     +                       - E(2,LV) * XAR(LV,3) * YAR(LV,1)
               FDEDF(LV,3) = - E(6,LV) * XAR(LV,3) * YAR(LV,1)  
     +                       - E(2,LV) * YAR(LV,3) * XAR(LV,1)
               FDEDF(LV,4) = -(E(2,LV)+E(6,LV))* XAR(LV,1) * YAR(LV,1)
   24         CONTINUE
           ELSE
             DO 23  LV = 1, LVECT
               FDEDF(LV,1) =   E(IB4(IB),LV) * XAR(LV,3) * XAR(LV,3)  
     +             +  E(IB1(IB),LV) * YAR(LV,3) * YAR(LV,3)
               FDEDF(LV,2) = E(IB1(IB),LV) * YAR(LV,1) * YAR(LV,3)  
     +             +  E(IB4(IB),LV) * XAR(LV,1) * XAR(LV,3)
               FDEDF(LV,3) =   FDEDF(LV,2)
               FDEDF(LV,4) =   E(IB1(IB),LV) * YAR(LV,1) * YAR(LV,1)  
     +             +  E(IB4(IB),LV) * XAR(LV,1) * XAR(LV,1)
   23        CONTINUE
          ENDIF
        ENDIF
C
C     CALCUL DE AE  ( CONTRIBUTION DU BLOC )
C      1.  GESTION DES BLOCS ( IBLOC )
C      2.  PASSAGE AU RANGEMENT PAR D.L. ( IJT )
C
      DO 25 J=1,6
         IFIN = J
         IF(IB .EQ. 2) IFIN = 6
         DO 26 I=1,IFIN 
            I1 = IJT(IBLT(IB) + I)
            J1 = IJT(JBLT(IB) + J)
            II = MIN(I1,J1)
            JJ = MAX(I1,J1)
            KK = JJ * ( JJ -1 ) / 2  + II
            DO 27 LV = 1,LVECT
               AE(LV,KK) = FDEDF(LV,1)*H1(I,J) + FDEDF(LV,2)*H2(I,J)
     +             + FDEDF(LV,3)*H3(I,J) + FDEDF(LV,4)*H4(I,J)
   27       CONTINUE 
   26    CONTINUE
   25    CONTINUE
   30 CONTINUE
C
      END
