      SUBROUTINE IMBC (M,XM,DM,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     &                 NFB1,NFB2,NIB1,NIB2)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C              S.P. IMBC
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    BUT  : IMPRIMER LA SOLUTION DU PROLBLEME DE COQUE ( ELEMENTS
C    ---    D'ARGYRIS TRIA_ARGC ET ARGYRIS_GANEV TRIA_ARGA ) DANS
C           LE REPERE DE REFERENCE.( LOCAL ==> GLOBAL )
C    PARAMETRES  :
C    ----------
C     M,XM,DM    : TABLEAU DE TRAVAIL
C     NF(NI)MAIL : S.D. MAIL
C     NF(NI)COOR : S.D. COOR
C     NF(NI)B    : S.D. B CONTENANT LA SOLUTION CALCULEE DANS LE
C                  REPERE LOCAL.
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : A. HASSIM INRIA JUIN 1983
C  ..................................................................
      CHARACTER*4 CHAR4,KTITRE*80,KINFO*80 
      DOUBLE PRECISION DM(*),A(3,3),ULOCAL(3),UGLOBA(3),PHI(3,11),
     +       X2,Y2,RA,ACON(3),BMIX(4),PVEC(3),GLAM(4,12),GM(4,12),
     +       ACOV(3),BCOV(3)
      DIMENSION M(*),XM(*),NZTYNO(25),NZCOOR(16),NZB(16)
      COMMON /TRAVA1/ NTITRE(20),IFILL1(9),IMPRE,IFILL(3)  
  100 FORMAT(80('-'),/,' | NOE ','| X GLOBAL ','| Y GLOBAL ',
     +       '| Z GLOBAL ','| MNEM ',
     +       '|  SOL LOCALE   ','|  SOL GLOBALE  |',/,80('-'))
  150 FORMAT(1X,78('&')/' MODULE IMBC : ',20A4)  
  300 FORMAT(' | ',I3,' |',G10.4,'|',G10.4,'|',G10.4,
     +       '| ',A4,' | ',D13.6,' | ',D13.6,' | ',/,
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
  400 FORMAT(' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',A4,' | ',13X,' | ',13X,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',13X,' | ',13X,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',D13.6,' | ',13X,' | ')
  410 FORMAT(' | ',I3,' |',G10.4,'|',G10.4,'|',G10.4,
     +       '| ',A4,' | ',D13.6,' | ',13X,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',D13.6,' | ',13X,' | ',/,
     +       ' | ',3X,' | ',8X,' | ',8X,' | ',8X,
     +       ' | ',4X,' | ',13X,' | ',13X,' | ')
  900 FORMAT(80('&')/' M O D U L E   I M B C : ',20A4/80('&'))
C
      IMPRIM = IINFO('I')
      KTITRE = KINFO('TITRE')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150) KTITRE
      NFCOOS = 0
      NICOOS = NICOOR+1
      NTCOOS = 0
      IMPRES = IMPRE
      IMPRE  = 0
      CALL CORNOE(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFCOOS,NICOOS,NTCOOS)
      CALL INICSD(M,'COOR',NICOOS,NZCOOR,16,NCCOOS,ICCOOS)
      IACOO4 = NZCOOR(15)
      NFMAIL = 0
C
      NFTYNO = 0
      NITYNO = 1
      NTATYN = 0
      CALL COTYNO(M,NFMAIL,NIMAIL,NFTYNO,NITYNO,NTATYN)
      CALL INICSD(M,'TYNO',NITYNO,NZTYNO,25,NCTYNO,IACTYN)
      IMPRE  = IMPRES
C  ARGYRIS (IARGA=0) ; GANEV (IARGA=1)
      IARGA = 1
      MAX   = 3
      IF (NZTYNO(16) .EQ. 33) THEN
         IARGA = 0
         MAX   = 6
      END IF
C
C    RESTAURATION DE B
C    -----------------
      CALL SDREST(M,'B   ',NFB1,NIB1,NZB,16,NCB1,ICB1)
      IAB4  = NZB(15)
      IAB2  = NZB(9)
      IF(NFB1 .GT. 0) READ(NFB1) LE,(M(IAB4+I-1),I=1,LE)
      NOE   = M(IAB2+6)
C
C   EN VUE DE SAUVEGARDE
C   --------------------  
      IF (NIB2 .GE. 0) THEN
         CALL COPISD(M,'B   ',5,NIB1,NCB1,ICB1,NIB2,NCB2,ICB2)
         CALL INICSD(M,'B   ',NIB2,NZB,16,NCB2,ICB2)
         IAB4S = NZB(15)
      ENDIF
C
C    TABLEAU NMEM : - LES MNEMONIQUES DES D.L. ASSOCIES.
C    ----------------------------------------------------
      IAMNEM = 0
      LMNEM  = 8
      CALL READRE(4,'MNEM',IAMNEM,LMNEM,M,NSORTI)
               M(IAMNEM)     = ICHAR4(' VN ')
               M(IAMNEM + 1) = ICHAR4(' DX ')
               M(IAMNEM + 2) = ICHAR4(' DY ')
               M(IAMNEM + 3) = ICHAR4('DDXX')
               M(IAMNEM + 4) = ICHAR4('DDYY')
               M(IAMNEM + 5) = ICHAR4('DDXY')
               M(IAMNEM + 6) = ICHAR4(' VN ')
               M(IAMNEM + 7) = ICHAR4(' DN ')
C
C  CALCUL EN CHAQUE NOEUD
C
      IND     = 0
      DO 18 I = 1,NOE
C       -------CALCUL DE X , Y , Z GLOBAUX---------
        X2      = XM(IACOO4 + 2*(I-1))
        Y2      = XM(IACOO4 + 2*(I-1) + 1)
        CALL CARTFI(X2,Y2,PHI,INDEP)
        X       = PHI(1,1)
        Y       = PHI(2,1)
        Z       = PHI(3,1)
        NUPASS = 1
        IF (IMPRE .GT. 0) WRITE (IMPRIM,100)
C       -------CALCUL DE LA MATRICE DE PASSAGE LOCAL => GLOBAL
C                    (GEOMETRIE DIFFERENTIELLE)
        CALL CALGEO(PHI,RA,ACON,BMIX,PVEC,GLAM,GM,ACOV,BCOV)
        DO 1 I1 = 1 , 3
        A(I1,1)  = ACON(1) * PHI(I1,2) + ACON(2) * PHI(I1,3)
        A(I1,2)  = ACON(2) * PHI(I1,2) + ACON(3) * PHI(I1,3)
        A(I1,3)  = PVEC(I1)
    1   CONTINUE
        NUTYNO  = M(NZTYNO(24) + I - 1)
        IF (NUTYNO .EQ. 2) GO TO 11
C  SOMMET
          DO 5 J = 1 , 6
          IF ( (IARGA * J) .GE. 4) THEN
            IF (IMPRE .GT. 0) WRITE (IMPRIM,400) 
     +               M(IAMNEM+J-1),DM(IAB4/2 + IND + J + 6)
            GO TO 5
          END IF
C       -------ON RECUPERE LES 3 COMPOSANTES LOCALES-------
        ULOCAL(1) = DM(IAB4/2 + IND + J)
        ULOCAL(2) = DM(IAB4/2 + IND + J + MAX)
        ULOCAL(3) = DM(IAB4/2 + IND + J + 2*MAX)
C       -------ON CALCULE LES 3 COMPOSANTES DE U_GLOBAL----
        DO 2 K1    = 1 , 3
        UGLOBA(K1) = 0.D0
    2   CONTINUE
        DO 3 K1 = 1 , 3
           UGLOBA(1) = UGLOBA(1) + A(1,K1) * ULOCAL(K1)
           UGLOBA(2) = UGLOBA(2) + A(2,K1) * ULOCAL(K1)
           UGLOBA(3) = UGLOBA(3) + A(3,K1) * ULOCAL(K1)
    3   CONTINUE
        IF (NIB2 .GE. 0) THEN
            DM(IAB4S/2 + IND + J) =  UGLOBA(1)
            DM(IAB4S/2 + IND + J + MAX) =  UGLOBA(2)
            DM(IAB4S/2 + IND + J + 2*MAX) =  UGLOBA(3)
        END IF
C       -------IMPRESSIONS
        IF(NUPASS .GT. 1) GO TO 4
        IF (IMPRE .GT. 0) WRITE (IMPRIM,300) I,X,Y,Z,
     +                     M(IAMNEM+J-1),ULOCAL(1),UGLOBA(1),
     +                     ULOCAL(2),UGLOBA(2),ULOCAL(3),UGLOBA(3)
        NUPASS = 2
        GO TO 5
    4   CONTINUE
        IF (IMPRE .GT. 0) WRITE (IMPRIM,310) M(IAMNEM+J-1),
     +     ULOCAL(1),UGLOBA(1),ULOCAL(2),UGLOBA(2),ULOCAL(3),UGLOBA(3)
    5   CONTINUE
        IND   = IND + 18 - 6 * IARGA
        GO TO 18
   11   CONTINUE
        IF(IARGA .EQ. 1) THEN
C  MILIEU GANEV : VN
             IF (IMPRE .GT. 0) WRITE (IMPRIM,410) I,X,Y,Z,
     +          M(IAMNEM+6),DM(IAB4/2+IND+1), DM(IAB4/2 + IND + 3)
             IND = IND + 2
           END IF
C  MILIEU ARGYRIS GANEV : DN
C       -------ON RECUPERE LES 3 COMPOSANTES LOCALES-------
        ULOCAL(1) = DM(IAB4/2 + IND + 1 - IARGA)
        ULOCAL(2) = DM(IAB4/2 + IND + 2 )
        ULOCAL(3) = DM(IAB4/2 + IND + 3 )
C       -------ON CALCULE LES 3 COMPOSANTES DE U_GLOBAL----
        DO 6 K1    = 1 , 3
        UGLOBA(K1) = 0.D0
    6   CONTINUE
        DO 7 K1 = 1 , 3
        UGLOBA(1) = UGLOBA(1) + A(1,K1) * ULOCAL(K1)
        UGLOBA(2) = UGLOBA(2) + A(2,K1) * ULOCAL(K1)
        UGLOBA(3) = UGLOBA(3) + A(3,K1) * ULOCAL(K1)
    7   CONTINUE
        IF (IARGA.EQ.0 .AND. IMPRE .GT. 0) WRITE (IMPRIM,300) 
     +                I,X,Y,Z,M(IAMNEM+7),ULOCAL(1),
     +                UGLOBA(1),ULOCAL(2),UGLOBA(2),ULOCAL(3),UGLOBA(3)
        IF (IARGA.EQ.1 .AND. IMPRE .GT. 0) WRITE (IMPRIM,310) 
     +                M(IAMNEM+7),ULOCAL(1),
     +                UGLOBA(1),ULOCAL(2),UGLOBA(2),ULOCAL(3),UGLOBA(3)
        IF (NIB2 .GE. 0) THEN
            DM(IAB4S/2 + IND + 1 - IARGA) =  UGLOBA(1)
            DM(IAB4S/2 + IND + 2) =  UGLOBA(2)
            DM(IAB4S/2 + IND + 3) =  UGLOBA(3)
        END IF
        IND       = IND + 3
   18   CONTINUE 
        IF (NIB2 .GE. 0)  THEN
            CALL SDSAUV(M,'B   ',NFB2,NIB2,NZB,16,NCB2,ICB2,NMNOP)
            WRITE(NFB2) LE,(M(IAB4S+I-1),I=1,LE)
        ENDIF
      END
