      SUBROUTINE FACM1D(M,LBDP,LBDPL,NCODSA,ND,VTG,NOE,NOEFF,ITAB,
     +                  BDC4,NFBDCL,NIBDCL,CLIM,NFNDL1,NINDL1,BB1,
     +                  BB2,BTR,A1,M1,A2,M2,A3,M3,MPLR)
C ********************************************************************
C  CE SOUS-PROGRAMME EST APPELLE PAR FACMAF
C ....................................................................
C  BUT :
C  ----
C       FACTORISER LA MATRICE DU SYSTEME FRONTIERE
C
C --------------------------------------------------------------------
C  LES PARAMETRES :
C  --------------
C      M      : SUPER TABLEAU
C      LBDP   : PLUS GRANDE DIFFERENCE ENTRE DEUX NOEUDS D UN MEME
C               ELEMENT
C      LBDPL  : PLUS GRANDE DIFFERENCE ENTRE DEUX D.L D UN MEME ELEMENT
C      NCODSA : NO CODE DU STOCKAGE DE A
C                  1 A SYMETRIQUE,STOCKAGE PAR D.L
C                 -1 A NON SYMETRIQUE,STOCKAGE PAR D.L
C      ND     : NOMBRE DE D.L CONSTANT PAR NOEUD
C               0 SINON
C      VTG    : VALEUR DE BLOCKAGE DES COND AUX LIMITE
C      NOE    : NOMBRE DE NOEUDS
C      NOEFF  : NOMBRE DE NOEUDS FRONTIERE
C -------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU      INRIA
C ------------------------------------------------------------------
C
      DOUBLE PRECISION A1,A2,A3,BB1,BB2,BTR,CLIM,DIAG,DSQRT,F,SA,VAL
      LOGICAL TEST
      DOUBLE PRECISION MPLR
      DIMENSION M(*),M3(*),M1(*),A3(*),A1(*),ITAB(*),BDC4(*),
     +          BTR(*),MPLR(*),BB1(*),BB2(*),CLIM(*)
     +          ,M2(*),A2(*)
      COMMON /UNITES/ LECTEU,IMPRIM,IIIIII(30)
      COMMON /TRAVA1/ NX(28),LONREE,IMPRE,IFILL(3)
      COMMON /ALBDCL/ NEBDCL,NBDC1,IABDC1,LBDC1,
     +                       NBDC0,IABDC0,LBDC0,
     +                       NBDC2,IABDC2,LBDC2,
     +                       NBDC3,IABDC3,LBDC3,
     +                       NBDC4,IABDC4,LBDC4,
     +                       NBDC5,IABDC5,LBDC5,
     +                       NBDC6,IABDC6,LBDC6
      COMMON /ALNDL1/ NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
 1000 FORMAT(/'  COLONNE NO ',I4)
 1001 FORMAT(' SECOND MEMBRE AVEC CONDITIONS AUX LIMITES'/
     +       4(' BB1(',I4,')=',D15.7))
 1002 FORMAT(/3((' B(',I4,')=',D25.17)))
 1003 FORMAT( ' J=',I3,'COEFF DIAG. AU CARRE=',D25.17)
 1004 FORMAT(//' MATRICE AUXILIAIRE FACTORISEE '//
     +       (3('  MPLR(',I6,')=',D25.17)))
C     INITIALISATIONS
C      ---------------
      NP1   = NOE+1
      NTDL  = NDL(NP1)
      NDCC  = 1
      IMP1  = IMPRE
C
C BOUCLE SUR LES COLONNES
C --------------------------
      TEST   = .FALSE.
      NFBDC1 = 0
      DO 10 J = 1,NOEFF
         IF(IMP1.GE.2) WRITE (IMPRIM,1000 ) J
         IF(J.GT.2) IMPRE = 0
C        INITIALISER BB1
         DO 1 K = 1,NTDL
              BB1(K) = 0.D0
    1    CONTINUE
C
C        PREMIER PROBLEME DE DIRICHLET
C        ------------------------------
C        CONDITIONS AUX LIMITES
         DO 2 K = 1,NOEFF
             CLIM(K) = 0.D0
    2    CONTINUE
         CLIM(J) = CLIM(J)+1.D0
C        M.A.J DE LA S.D BDCL-CELLE-CI EST ADRESSEE,APPEL AVEC NF = 0
         IND = 1
         CALL PRCO1D(NFBDC1,NOEFF,ITAB,IND,CLIM,VAL,BDC4)
C        PRISE EN COMPTE DES CONDITIONS AUX LIMITES UNIQUEMENT LE SECOND
         NIVO = 1
         IM = IMPRE
         IMPRE = 0
         CALL CLBD1D(M,M,NFBDC1,M(IABDC2),M(IABDC3),M(IABDC4),M3,A3,BB1,
     +               IMPRE,IABDC4,VTG,NDCC,NIVO,NTDL,LBDPL,NCODSA)
         IF(IM.EQ.5.AND.J.LE.2) WRITE (IMPRIM,1001 ) (I,BB1(I),I=1,NTDL)
         NIVO = 2
         CALL DRCH1D(M3,A3,BB1,NTDL,NDCC,NIVO,BB1)
         IMPRE = IM
C
         IF(J.LE.2.AND.IMPRE.GT.8) WRITE (IMPRIM,1002)
     +                             (K,BB1(K),K = 1,NTDL)
C        SECOND SYSTEME DE DIRICHLET
C        ------------------------------
C        CALCUL DU SECOND MEMBRE  B = MUA0*SOL U-ER SYSTEME
         CALL APBEBD(NCODSA,M1,A1,BB1,NDCC,NTDL,BB2)
C        TRANSFERT DANS BB1
         CALL TRTATA(BB2,BB1,NTDL*2)
C        CONDITIONS AUX LIMITES
         DO 4 K = 1,NOEFF
              CLIM(K) = 0.D0
    4    CONTINUE
C        M.A.J. DE BDCL
         VAL = 0.D0
         IND = 3
         CALL PRCO1D(NFBDC1,NOEFF,ITAB,IND,CLIM,VAL,BDC4)
         NIVO = 1
         IM   = IMPRE
         IMPRE = 0
         CALL CLBD1D(M,M,NFBDC1,M(IABDC2),M(IABDC3),M(IABDC4),M3,A3,BB2,
     +               IMPRE,IABDC4,VTG,NDCC,NIVO,NTDL,LBDPL,NCODSA)
         IF(IM.EQ.5.AND.J.LE.2) WRITE (IMPRIM,1001 )
     +                          (K,BB2(K),K = 1,NTDL)
C        REMONTEE,DESCENTE
C
         NIVO = 2
         CALL DRCH1D(M3,A3,BB2,NTDL,NDCC,NIVO,BB2)
         IMPRE = IM
C        CALCUL DE A(I,J) J FIXE A(I,J) = SOMME(W(I)$OMEGA(J)-
C                                         SOMME(GRAD(PSI(J)*GRAD(W(I)))
         IF(J.LE.2.AND.IMPRE.GT.8)WRITE (IMPRIM,1002)
     +                            (K,BB2(K),K = 1,NTDL)
         CALL APBEBD(NCODSA,M2,A2,BB2,NDCC,NTDL,BTR)
         DO 5 K = 1,NTDL
              BTR(K) = BB1(K)-BTR(K)
    5    CONTINUE
         IF(TEST) GO TO 8
C
C        PREMIERE LIGNE
C        --------------------
         IF(BTR(ITAB(J)).LT.0)
     +   WRITE (IMPRIM,1003) J,BTR(ITAB(J))
         MPLR(1) = DSQRT(BTR(ITAB(1)))
         IF(NOEFF.LT.2) GO TO 11
         DO 6 I = 2,NOEFF
              MPLR(I*(I-1)/2+1) = BTR(ITAB(I))/MPLR(1)
    6    CONTINUE
         TEST = .TRUE.
         GO TO 10
C
C        LES AUTRES LIGNES
C        ---------------------
    8    CONTINUE
         JJ = J*(J-1)/2
C
C        CALCUL DE L(I,J)
         SA = 0.D0
         J1 = J-1
         DO 9 K = 1,J1
              SA = SA+MPLR(JJ+K)*MPLR(JJ+K)
    9    CONTINUE
         DIAG = BTR(ITAB(J))-SA
         IF((BTR(ITAB(J))-SA).LT.0)
     +   WRITE (IMPRIM,1003) J,DIAG
         MPLR(J*(J+1)/2) = DSQRT(BTR(ITAB(J))-SA)
         IF(J.GE.NOEFF) GO TO 11
         J2 = J+1
         DO 12 I = J2,NOEFF
               SA = 0.D0
               DO 13 K = 1,J1
                     SA = SA+MPLR(I*(I-1)/2+K)*MPLR(JJ+K)
   13          CONTINUE
               MPLR(I*(I-1)/2+J) = (BTR(ITAB(I))-SA)/MPLR(J*(J+1)/2)
   12    CONTINUE
   10 CONTINUE
   11 CONTINUE
      IMPRE = IMP1
      IF(IMPRE.LT.2) RETURN
      L = NOEFF*(NOEFF+1)/2
      WRITE (IMPRIM,1004 ) (I,MPLR(I),I = 1,L)
      END
