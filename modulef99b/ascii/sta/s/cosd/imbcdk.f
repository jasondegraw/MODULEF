      SUBROUTINE IMBCDK(M,XM,DM,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     &                NFB1,NFB2,NIB1,NIB2)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    S.P. IMBCDK
C                    ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : IMPRIMER LA SOLUTION DU PROLBLEME DE COQUE (ELEMENT 'TRIA DKTC')
C       DANS LE REPERE DE REFERENCE (LOCAL ==> GLOBAL)
C
C PARAMETRES :
C ----------
C       M,XM,DM    : TABLEAU DE TRAVAIL
C       NF(NI)MAIL : S.D. MAIL
C       NF(NI)COOR : S.D. COOR
C       NF(NI)B    : S.D. B CONTENANT LA SOLUTION CALCULEE DANS LE
C                    REPERE LOCAL
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A. HASSIM INRIA JUIN 1983
C MODIFIEE PAR : PILAR MATO (SANTIAGO DE COMPOSTELA) * JUILLET 1992 *
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80 
      DOUBLE PRECISION DM(*),A(3,3),ULOCAL(3),UGLOBA(3),PHI(3,11),
     +       X2,Y2,RA,ACON(3),BMIX(4),PVEC(3),GLAM(4,13),GM(4,13),
     +       ACOV(3),BCOV(3)
      DIMENSION M(*),XM(*),NZTYNO(25),NZCOOR(16),NZB(16)
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)  
C
  100 FORMAT(80('-'),/,' | NOE ','| X GLOBAL ','| Y GLOBAL ',
     +       '| Z GLOBAL ','| MNEM ',
     +       '|  SOL LOCALE   ','|  SOL GLOBALE  |',/,80('-'))
  150 FORMAT(1X,78('&')/' MODULE IMBCDK : ',20A4)  
  300 FORMAT(' | ',I3,' |',G10.4,'|',G10.4,'|',G10.4,
     +       ' | ',A4,' | ',D13.6,' | ',D13.6,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',D13.6,' | ',D13.6,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',D13.6,' | ',D13.6,' | ')
  310 FORMAT(' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',A4,' | ',D13.6,' | ',D13.6,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',D13.6,' | ',D13.6,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',D13.6,' | ',D13.6,' | ')
  400 FORMAT(' | ',I3,' |',G10.4,'|',G10.4,'|',G10.4,
     +       '| ',A4,' | ',D13.6,' | ',13X,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',D13.6,' | ',13X,' | ')
  900 FORMAT(80('&')/' M O D U L E   I M B C : ',20A4/80('&'))
C
      IMPRIM = IINFO('I')
      KTITRE = KINFO('TITRE')
C
      IF (IMPRE .NE. 0) WRITE (IMPRIM,150) KTITRE
      NFCOOS = 0
      NICOOS = NICOOR + 1
      NTCOOS = 0
      IMPRES = IMPRE
      IMPRE  = 0
      CALL CORNOE(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFCOOS,NICOOS,NTCOOS)
      CALL INICSD(M,'COOR',NICOOS,NZCOOR,16,NCCOOS,ICCOOS)
      IACOO4 = NZCOOR(15)
      NFMAIL = 0
      NFTYNO = 0
      NITYNO = 1
      NTATYN = 0
      CALL COTYNO(M,NFMAIL,NIMAIL,NFTYNO,NITYNO,NTATYN)
      CALL INICSD(M,'TYNO',NITYNO,NZTYNO,25,NCTYNO,IACTYN)
      IMPRE  = IMPRES
C 
C     RESTAURATION DE B
C     -----------------
C
      CALL SDREST(M,'B   ',NFB1,NIB1,NZB,16,NCB1,ICB1)
      IAB4  = NZB(15)
      IAB2  = NZB(9)
      IF(NFB1 .GT. 0) READ(NFB1) LE,(M(IAB4+I-1),I=1,LE)
      NOE   = M(IAB2+6)
C
C     EN VUE DE SAUVEGARDE
C     --------------------  
C
      IF (NIB2 .GE. 0) THEN
        CALL COPISD(M,'B   ',5,NIB1,NCB1,ICB1,NIB2,NCB2,ICB2)
        CALL INICSD(M,'B   ',NIB2,NZB,16,NCB2,ICB2)
        IAB4S = NZB(15)
      ENDIF
C
C     TABLEAU NMEM : LES MNEMONIQUES DES D.L. ASSOCIES
C     ------------------------------------------------
C
      IAMNEM = 0
      LMNEM  = 2
      CALL READRE(4,'MNEM',IAMNEM,LMNEM,M,NSORTI)
           M(IAMNEM)     = ICHAR4('DEPL')
           M(IAMNEM + 1) = ICHAR4('ROTA')
C
C     CALCUL EN CHAQUE NOEUD
C     ----------------------
C
      IND     = 0
      DO 18 I = 1, NOE
C
C     -------CALCUL DE X , Y , Z GLOBAUX---------
C
        X2      = XM(IACOO4 + 2*(I-1))
        Y2      = XM(IACOO4 + 2*(I-1) + 1)
        NOP     = 0
        CALL CARTFI(X2,Y2,PHI,NOP)
        X       = PHI(1,1)
        Y       = PHI(2,1)
        Z       = PHI(3,1)
        NUPASS = 1
C
        IF (IMPRE .GT. 0) WRITE (IMPRIM,100)
        NUTYNO  = M(NZTYNO(24) + I - 1)
C
        IF (NUTYNO .EQ. 1) THEN
C
C       -------CALCUL DE LA MATRICE DE PASSAGE LOCAL => GLOBAL
C                    (GEOMETRIE DIFFERENTIELLE)
C
        CALL CALGEC(PHI,RA,ACON,BMIX,PVEC,GLAM,GM,ACOV,BCOV,NOP)
C
        DO 1 I1 = 1, 3
          A(I1,1)  = ACON(1) * PHI(I1,2) + ACON(2) * PHI(I1,3)
          A(I1,2)  = ACON(2) * PHI(I1,2) + ACON(3) * PHI(I1,3)
          A(I1,3)  = PVEC(I1)
    1   CONTINUE
C
C  SOMMET
C
        DO 5 J = 1, 2
C
C       -------ON RECUPERE LES 3 COMPOSANTES LOCALES-------
C
          IF (J .EQ. 1) THEN
        ULOCAL(1) = DM(IAB4/2 + IND + 1)
        ULOCAL(2) = DM(IAB4/2 + IND + 2)
        ULOCAL(3) = DM(IAB4/2 + IND + 3)
          ELSE
   20   ULOCAL(1) = DM(IAB4/2 + IND + 4)
        ULOCAL(2) = DM(IAB4/2 + IND + 5)
        ULOCAL(3) = 0.D0
          END IF
C
C         -------ON CALCULE LES 3 COMPOSANTES GLOBALES-------
C
          DO 2 K1 = 1, 3
            UGLOBA(K1) = 0.D0
    2     CONTINUE
          DO 3 K1 = 1, 3
            UGLOBA(1) = UGLOBA(1) + A(1,K1) * ULOCAL(K1)
            UGLOBA(2) = UGLOBA(2) + A(2,K1) * ULOCAL(K1)
            UGLOBA(3) = UGLOBA(3) + A(3,K1) * ULOCAL(K1)
    3     CONTINUE
C
C       -------IMPRESSIONS-------
C
        IF (NUPASS .GT. 1) GO TO 4
        IF (IMPRE .GT. 0) WRITE (IMPRIM,300) I,X,Y,Z,
     +                     M(IAMNEM+J-1),ULOCAL(1),UGLOBA(1),
     +                     ULOCAL(2),UGLOBA(2),ULOCAL(3),UGLOBA(3)
        NUPASS = 2
        GO TO 5
    4   CONTINUE
C
        IF (IMPRE .GT. 0) WRITE (IMPRIM,310) M(IAMNEM+J-1),
     +     ULOCAL(1),UGLOBA(1),ULOCAL(2),UGLOBA(2),ULOCAL(3),UGLOBA(3)
    5   CONTINUE
        IND = IND + 5
        ELSE
C
C  MILIEU : VN
C
             IF (IMPRE .GT. 0) WRITE (IMPRIM,400) I,X,Y,Z,
     +          M(IAMNEM),DM(IAB4/2+IND+1), DM(IAB4/2+IND+2)
             IND = IND + 2
           END IF
   18 CONTINUE 
C
        IF (NIB2 .GE. 0)  THEN
            CALL SDSAUV(M,'B   ',NFB2,NIB2,NZB,16,NCB2,ICB2,NMNOP)
            WRITE(NFB2) LE,(M(IAB4S+I-1),I=1,LE)
        ENDIF
      RETURN
      END
