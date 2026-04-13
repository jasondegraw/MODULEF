      SUBROUTINE CO2P1D(M,XM,DM,NFNOPO,NINOPO,NFB,NIB,NPROV,SF,S,NOE,
     &                  NELEM,IASTRE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CORRECTEURS CF. RAPPORT INRIA 101 HOMOGENEISATION
C  ---   PAR ELEMENTS FINIS DES MODULES DE COMPORTEMENTS ELASTIQUES DE
C        MATERIAUX COMPOSITES.(1981 PAGE 12-13)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. HASSIM INRIA
C .....................................................................
      INTEGER M(*)
      REAL XM(*),X(4),Y(4)
      COMMON/TENRES/C1111R,C1122R,C1133R,C1123R,C1113R,C1112R,C2222R,
     &              C2233R,C2223R,C2213R,C2212R,C3333R,C3323R,C3313R,
     &              C3312R,C2323R,C2313R,C2312R,C1313R,C1312R,C1212R
      COMMON/TENFIB/C1111F,C1122F,C1133F,C1123F,C1113F,C1112F,C2222F,
     &              C2233F,C2223F,C2213F,C2212F,C3333F,C3323F,C3313F,
     &              C3312F,C2323F,C2313F,C2312F,C1313F,C1312F,C1212F
      COMMON/TENCOM/Q1111,Q1122,Q1133,Q1123,Q1113,Q1112,Q2222,
     &              Q2233,Q2223,Q2213,Q2212,Q3333,Q3323,Q3313,
     &              Q3312,Q2323,Q2313,Q2312,Q1313,Q1312,Q1212
      DOUBLE PRECISION C1111R,C1122R,C1133R,C1123R,C1113R,C1112R,C2222R,
     &                 C2233R,C2223R,C2213R,C2212R,C3333R,C3323R,C3313R,
     &                 C3312R,C2323R,C2313R,C2312R,C1313R,C1312R,C1212R,
     &                 C1111F,C1122F,C1133F,C1123F,C1113F,C1112F,C2222F,
     &                 C2233F,C2223F,C2213F,C2212F,C3333F,C3323F,C3313F,
     &                 C3312F,C2323F,C2313F,C2312F,C1313F,C1312F,C1212F,
     &                 Q1111,Q1122,Q1133,Q1123,Q1113,Q1112,Q2222,
     &                 Q2233,Q2223,Q2213,Q2212,Q3333,Q3323,Q3313,
     &                 Q3312,Q2323,Q2313,Q2312,Q1313,Q1312,Q1212,
     &                 S,SF
      DOUBLE PRECISION DM(*),XEL(4,4),YEL(4,4),ZTH(4,2),X32,Y31,
     &    X21,T(20),TT(20),DFINDP(2,4),DELT1,DELT2,DELT3,DELT4,DELTA
      COMMON/ALNOPO/NZNOPO(19)
      COMMON/ALB/NZB(16)
C --- RESTAURER S.D. B THERMIQUE SI NIB = 1 ; ELASTIQUE SI NIB = 2
      CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB,IACB)
      IAB4  = NZB(15)
      IF(NFB .GT. 0) READ(NFB) LE,(M(IAB4+I-1),I=1,LE)
C  TABLEAUX PARAMETRES DE CLNOPO ( LONGUEUR MAJOREE )
      LONG   = 50
      CALL READRE(2,'XCOO',IACOOR,LONG,M,NRET)
      CALL READRE(1,'POIN',IAPOIN,LONG,M,NRET)
      CALL READRE(1,'NOEU',IANOEU,LONG,M,NRET)
      CALL READRE(1,'NREF',IAREF,26,M,NRET)
C
      CALL SDREST(M,'NOPO',NFNOPO,NINOPO,NZNOPO,19,NCNOPO,IACNOP)
      IANOP2 = NZNOPO(9)
      IANOP4 = NZNOPO(15)
      IANOP5 = NZNOPO(18)
      NELEM  = M(IANOP2+4)
      NOE    = M(IANOP2+14)
      IA     = IANOP5
      SF     = 0.
      S      = 0.
C ... ADRESSAGE DU TABLEAU DES SIGMAIJ( WRS ) AU 1-ER APPEL
      IF (NPROV .EQ. 2) THEN
        LSTRES  = 2 * 36 * NELEM
        CALL READRE(5,'STRE',IASTRE,LSTRES,M,NRET)
        CALL AZEROD(36*NELEM,1,1,DM( (IASTRE + 1) / 2 ))
      END IF
C --- BOUCLE SUR LES ELEMENTS
      DO 60 I = 1 , NELEM
        CALL AZEROD(20,1,1,T)
        CALL CLNOPO(M,M,IANOP2,IANOP4,IA,NCGE,NDSDE,NNO,M(IANOEU),
     +              NPO,M(IAPOIN),XM(IACOOR),M(IAREF))
        DO 61 I1 = 1 , NPO
C    ---  COORDONNEES DES POINTS
          X(I1) = XM(IACOOR + 2 * (I1 - 1) )
          Y(I1) = XM(IACOOR + 2 * (I1 - 1) + 1)
 61     CONTINUE
        X21  = X(2) - X(1)
        Y21  = Y(2) - Y(1)
        X31  = X(3) - X(1)
        Y31  = Y(3) - Y(1)
        X32  = X(3) - X(2)
        Y32  = Y(3) - Y(2)
        IF(NCGE .EQ. 3) THEN
C    ---  TRIANGLE : DFINDP(2,3) = INVERSE [DF] * DP (ELEMENT REFERENCE)
C    ---  3 POINTS (0,0),(1,0),(0,1) DU SCHEMA D'INTEGRATION NUMERIQUE
          DELTA = ABS( (X21*Y31-X31*Y21)*0.5D0 )
          DFINDP(1,1) =-.5 * Y32
          DFINDP(1,2) = .5 * Y31
          DFINDP(1,3) =-.5 * Y21
          DFINDP(2,1) = .5 * X32
          DFINDP(2,2) =-.5 * X31
          DFINDP(2,3) = .5 * X21
        ELSE IF(NCGE .EQ. 4)THEN
C    ---  QUADRANGLE : DFINDP(2,4) = INVERSE [DF] * DP (ELEMENT REFER.)
C    ---  4 POINTS (0,0),(1,0),(1,1),(0,1) DU SCHEMA D'INTEG. NUMERIQUE
          X42  = X(4) - X(2)
          Y42  = Y(4) - Y(2)
          X43  = X(4) - X(3)
          Y43  = Y(4) - Y(3)
          X41  = X(4) - X(1)
          Y41  = Y(4) - Y(1)
          DELT1  = X21*Y41 - X41*Y21
          DELT2  = X21*Y32 - X32*Y21
          DELT3  = X32*Y43 - X43*Y32
          DELT4  = X41*Y43 - X43*Y41
          DELTA = .25 * ( ABS(DELT1)+ABS(DELT2)+ABS(DELT3)+ABS(DELT4) )
          DFINDP(1,1) = .25 * (-Y42 -Y32      -Y43)
          DFINDP(1,2) = .25 * ( Y41 +Y31 -Y43     )
          DFINDP(1,3) = .25 * (     -Y21 +Y42 +Y41)
          DFINDP(1,4) = .25 * (-Y21      -Y32 -Y31)
          DFINDP(2,1) = .25 * ( X42 +X32      +X43)
          DFINDP(2,2) = .25 * (-X41 -X31 +X43     )
          DFINDP(2,3) = .25 * (      X21 -X42 -X41)
          DFINDP(2,4) = .25 * ( X21      +X32 +X31)
        END IF
        IF (NPROV .EQ. 2) THEN
C    ---  CALCUL DES INTEGRALES T1,...,T13 (CF. RAPPORT INRIA 101 P. 12)
C    ---  KHI(11),KHI(22),KHI(12),KHI(33) -> XEL(NPO,NDSM),YEL(NPO,NDSM)
          JAB4=IAB4/2+1
          DO 63 K1 = 1,NPO
            XEL(K1,1) = DM(JAB4 + 8 * (M(IANOEU+K1-1)-1) )
            XEL(K1,2) = DM(JAB4 + 8 * (M(IANOEU+K1-1)-1) +1)
            XEL(K1,3) = DM(JAB4 + 8 * (M(IANOEU+K1-1)-1) +2)
            XEL(K1,4) = DM(JAB4 + 8 * (M(IANOEU+K1-1)-1) +3)
            YEL(K1,1) = DM(JAB4 + 8 * (M(IANOEU+K1-1)-1) +4)
            YEL(K1,2) = DM(JAB4 + 8 * (M(IANOEU+K1-1)-1) +5)
            YEL(K1,3) = DM(JAB4 + 8 * (M(IANOEU+K1-1)-1) +6)
            YEL(K1,4) = DM(JAB4 + 8 * (M(IANOEU+K1-1)-1) +7)
            T( 1) = T( 1) + DFINDP(1,K1) * XEL(K1,1)
            T( 2) = T( 2) + DFINDP(2,K1) * XEL(K1,1)
            T( 3) = T( 3) + DFINDP(1,K1) * YEL(K1,1)
            T( 4) = T( 4) + DFINDP(2,K1) * YEL(K1,1)
            T( 5) = T( 5) + DFINDP(1,K1) * XEL(K1,3)
            T( 6) = T( 6) + DFINDP(2,K1) * XEL(K1,3)
            T( 7) = T( 7) + DFINDP(1,K1) * YEL(K1,3)
            T( 8) = T( 8) + DFINDP(2,K1) * YEL(K1,3)
            T( 9) = T( 9) + DFINDP(1,K1) * XEL(K1,2)
            T(10) = T(10) + DFINDP(2,K1) * YEL(K1,2)
            T(11) = T(11) + DFINDP(1,K1) * XEL(K1,4)
            T(12) = T(12) + DFINDP(2,K1) * YEL(K1,4)
C ...
            T(16) = T(16) + DFINDP(2,K1) * XEL(K1,2)
            T(17) = T(17) + DFINDP(1,K1) * YEL(K1,2)
            T(18) = T(18) + DFINDP(2,K1) * XEL(K1,4)
            T(19) = T(19) + DFINDP(1,K1) * YEL(K1,4)
C ...
 63       CONTINUE
        ELSE IF(NPROV .EQ. 1) THEN
          DO 64 K1 = 1,NPO
C    ---  CALCUL DES INTEGRALES T13,T14,T15 (CF. RAPPORT INRIA 101 P. 12
C    ---  KHI(13),KHI(23) -> ZTH(NPO,NDSM)
            ZTH(K1,1) = XM(IAB4 + 2 * (M(IAPOIN+K1-1)-1) )
            ZTH(K1,2) = XM(IAB4 + 2 * (M(IAPOIN+K1-1)-1) +1)
            T(13) = T(13) + DFINDP(1,K1) * ZTH(K1,1)
            T(14) = T(14) + DFINDP(2,K1) * ZTH(K1,1)
            T(15) = T(15) + DFINDP(2,K1) * ZTH(K1,2)
C ...
            T(20) = T(20) + DFINDP(1,K1) * ZTH(K1,2)
C ...
 64       CONTINUE
        END IF
C ...
        DO 65 II = 1 , 20
           TT(II) = T(II) /DELTA
 65     CONTINUE
C ---                                  RS
C    1ERE PARTIE : CALCUL DES SIGMA ( W  ) = BIJRS
C    (CF.THESE PISTRE P.45)        IJ
      ISTR  = (IASTRE - 1) / 2 + 36*(I - 1)
      IF( NDSDE .EQ. 1 .AND. NPROV .EQ. 2 ) THEN
        DM(ISTR+ 1) = -C1111F*TT( 1) - C1122F*TT( 4)+ C1111F
        DM(ISTR+ 2) = -C1111F*TT( 9) - C1122F*TT(10)+ C1122F
        DM(ISTR+ 3) = -C1111F*TT(11) - C1122F*TT(12)+ C1133F
        DM(ISTR+ 6) = -C1111F*TT( 5) - C1122F*TT( 8)
        DM(ISTR+ 7) = -C1122F*TT( 1) - C2222F*TT( 4)+ C1122F
        DM(ISTR+ 8) = -C1122F*TT( 9) - C2222F*TT(10)+ C2222F
        DM(ISTR+ 9) = -C1122F*TT(11) - C2222F*TT(12)+ C2233F
        DM(ISTR+12) = -C1122F*TT( 5) - C2222F*TT( 8)
        DM(ISTR+13) = -C1133F*TT( 1) - C2233F*TT( 4)+ C1133F
        DM(ISTR+14) = -C1133F*TT( 9) - C2233F*TT(10)+ C2233F
        DM(ISTR+15) = -C1133F*TT(11) - C2233F*TT(12)+ C3333F
        DM(ISTR+18) = -C1133F*TT( 5) - C2233F*TT( 8)
        DM(ISTR+31) = -C1212F*(TT( 2) + TT( 3))
        DM(ISTR+32) = -C1212F*(TT(16) + TT(17))
        DM(ISTR+33) = -C1212F*(TT(18) + TT(19))
        DM(ISTR+36) = -C1212F*(TT( 6) + TT( 7)) + C1212F
      ELSE IF( NDSDE .EQ. 1 .AND. NPROV .EQ. 1 ) THEN
        DM(ISTR+22) = -C2323F*(TT(15) - 1.)
        DM(ISTR+23) = -C2323F*TT(14)
        DM(ISTR+28) = -C1313F*TT(20)
        DM(ISTR+29) = -C1313F*(TT(13) - 1.)
      ELSE IF( NDSDE .EQ. 2 .AND. NPROV .EQ. 2 ) THEN
        DM(ISTR+ 1) = -C1111R*TT( 1) - C1122R*TT( 4)+ C1111R
        DM(ISTR+ 2) = -C1111R*TT( 9) - C1122R*TT(10)+ C1122R
        DM(ISTR+ 3) = -C1111R*TT(11) - C1122R*TT(12)+ C1133R
        DM(ISTR+ 6) = -C1111R*TT( 5) - C1122R*TT( 8)
        DM(ISTR+ 7) = -C1122R*TT( 1) - C2222R*TT( 4)+ C1122R
        DM(ISTR+ 8) = -C1122R*TT( 9) - C2222R*TT(10)+ C2222R
        DM(ISTR+ 9) = -C1122R*TT(11) - C2222R*TT(12)+ C2233R
        DM(ISTR+12) = -C1122R*TT( 5) - C2222R*TT( 8)
        DM(ISTR+13) = -C1133R*TT( 1) - C2233R*TT( 4)+ C1133R
        DM(ISTR+14) = -C1133R*TT( 9) - C2233R*TT(10)+ C2233R
        DM(ISTR+15) = -C1133R*TT(11) - C2233R*TT(12)+ C3333R
        DM(ISTR+18) = -C1133R*TT( 5) - C2233R*TT( 8)
        DM(ISTR+31) = -C1212R*(TT( 2) + TT( 3))
        DM(ISTR+32) = -C1212R*(TT(16) + TT(17))
        DM(ISTR+33) = -C1212R*(TT(18) + TT(19))
        DM(ISTR+36) = -C1212R*(TT( 6) + TT( 7)) + C1212R
      ELSE IF( NDSDE .EQ. 2 .AND. NPROV .EQ. 1 ) THEN
        DM(ISTR+22) = -C2323R*(TT(15) - 1.)
        DM(ISTR+23) = -C2323R*TT(14)
        DM(ISTR+28) = -C1313R*TT(20)
        DM(ISTR+29) = -C1313R*(TT(13) - 1.)
      END IF
C --- CALCUL DES QIJKH , DE S (SURFACE TOTALE), SF (SURFACE FIBRE), SM.
      S  = S + DELTA
      IF( NDSDE .EQ. 1 .AND. NPROV .EQ. 1 ) THEN
        SF = SF + DELTA
        Q1313=Q1313-C1313F*T(13)
        Q2313=Q2313-C2323F*T(14)
        Q2323=Q2323-C2323F*T(15)
      ELSE IF( NDSDE .EQ. 1 .AND. NPROV .EQ. 2 ) THEN
        SF = SF + DELTA
        Q1111=Q1111-C1111F*T(1)-C1122F*T(4)
        Q1112=Q1112-C1212F*(T(2)+T(3))
        Q1122=Q1122-C1122F*T(1)-C2222F*T(4)
        Q1133=Q1133-C1133F*T(1)-C2233F*T(4)
        Q1212=Q1212-C1212F*(T(6)+T(7))
        Q2212=Q2212-C1122F*T(5)-C2222F*T(8)
        Q3312=Q3312-C1133F*T(5)-C2233F*T(8)
        Q2222=Q2222-C1122F*T(9)-C2222F*T(10)
        Q2233=Q2233-C1133F*T(9)-C2233F*T(10)
        Q3333=Q3333-C1133F*T(11)-C2233F*T(12)
      ELSE IF( NDSDE .EQ. 2 .AND. NPROV .EQ. 1 ) THEN
        Q1313=Q1313-C1313R*T(13)
        Q2313=Q2313-C2323R*T(14)
        Q2323=Q2323-C2323R*T(15)
      ELSE IF( NDSDE .EQ. 2 .AND. NPROV .EQ. 2 ) THEN
        Q1111=Q1111-C1111R*T(1)-C1122R*T(4)
        Q1112=Q1112-C1212R*(T(2)+T(3))
        Q1122=Q1122-C1122R*T(1)-C2222R*T(4)
        Q1133=Q1133-C1133R*T(1)-C2233R*T(4)
        Q1212=Q1212-C1212R*(T(6)+T(7))
        Q2212=Q2212-C1122R*T(5)-C2222R*T(8)
        Q3312=Q3312-C1133R*T(5)-C2233R*T(8)
        Q2222=Q2222-C1122R*T(9)-C2222R*T(10)
        Q2233=Q2233-C1133R*T(9)-C2233R*T(10)
        Q3333=Q3333-C1133R*T(11)-C2233R*T(12)
      END IF
  60  CONTINUE
      RETURN
      END
