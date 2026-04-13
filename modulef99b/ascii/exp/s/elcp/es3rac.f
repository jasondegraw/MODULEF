      SUBROUTINE ES3RAC(M,DM,NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                  Z,SURM,LSURM,SURF,LSURF,ARETE,LARETE,POINT,
     +                  LPOINT,NOREF,NDSM,BE,NFPOBA,LCPT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU SECOND MEMBRE POUR L'ELEMENT DE RACCORD
C  ---   QUAD3RAC.
C  PARAMETRES D'ENTREE:
C   NOCAL : NO D'APPEL DU SP  1:INITIALISATION DES CARACTERISTIQUES DU
C                               TABLEAU DES SECONDS MEMBRES
C                             2:CALCUL DE CE TABLEAU
C   NOTEL : NOTEL(1) > 0 => ISOTROPE
C             '      < 0 => ANISOTROPE : NON PROGRAMME
C   NMMAST: NBRE DE MOTS DU TABLEAU
C   NTYTA : TYPE DU TABLEAU   (5:REELLE DOUBLE PRECISION)
C   NINDI : NBRE D'INDICES (2)
C   NSTOC : CODE DE STOCKAGE (ICI-1=NON SYMETRIQUE)
C   X,Y,Z : COORDONNEES DES SOMMETS DE L'ELEMENT
C   SURM  : CAS ISOTROPE : PLAQUE 1 : SURM(1)=MODULE DE YOUNG
C                                     SURM(2)=COFFICIENT DE POISSON
C                                     SURM(3)=EPAISSEUR
C                                     SURM(4)=0. EFFORTS GLOBAUX
C                                     SURM(4)=1. EFFORTS LOCAUX
C                          PLAQUE 2 : SURM(5)=MODULE DE YOUNG
C                                     SURM(6)=COFFICIENT DE POISSON
C                                     SURM(7)=EPAISSEUR
C                                     SURM(8)=0. EFFORTS GLOBAUX
C                                     SURM(8)=1. EFFORTS LOCAUX
C                                     SURM(9)=COEFFICIENT DE RAIDEUR A
C                                             L ELASTICITE A LA CHARNIER
C            CAS ANISOTROPE: PAS ENCORE PROGRAMME
C   LSURM  : NBRE DE MOTS DU TABLEAU SURM
C   SURF  : TABLEAU DES FORCES SURFACIQUES
C           PLAQUE 1 : SURF(I,1)= I-EME CHARGE AU SOMMET. 1ERE COMPOSANT
C                      SURF(I,2)= I-EME CHARGE AU SOMMET. 2EME COMPOSANT
C                      SURF(I,3)= I-EME CHARGE AU SOMMET. 3EME COMPOSANT
C           PLAQUE 2 : SURF(I,4)= I-EME CHARGE AU SOMMET. 1ERE COMPOSANT
C                      SURF(I,5)= I-EME CHARGE AU SOMMET. 2EME COMPOSANT
C                      SURF(I,6)= I-EME CHARGE AU SOMMET. 3EME COMPOSANT
C   LSURF : NBRE DE MOTS DU TABLEAU SURF
C   ARETE : TABLEAU DES FORCES LINEIQUES
C       PLAQUE 1 :  ARETE(I,1)= I-EME EFFORT SUR L ARETE.  (FX)
C                   ARETE(I,2)= I-EME EFFORT SUR L ARETE.  (FY)
C                   ARETE(I,3)= I-EME EFFORT SUR L ARETE.  (FZ)
C                   ARETE(I,4)= I-EME EFFORT SUR L ARETE.  (MT)
C       PLAQUE 2 :  ARETE(I,5)= I-EME EFFORT SUR L ARETE.  (FX)
C                   ARETE(I,6)= I-EME EFFORT SUR L ARETE.  (FY)
C                   ARETE(I,7)= I-EME EFFORT SUR L ARETE.  (FZ)
C                   ARETE(I,8)= I-EME EFFORT SUR L ARETE.  (MT)
C   LARETE: NBRE DE MOTS DU TABLEAU ARETE
C   POINT : TABLEAU DES FORCES PONCTUELLES (DIRAC) TABLEAU EST ASSEMBLE
C           DANS S.P. THERM3    ET CONDUIT A UN TABLEAU ASSOCIE A TAE
C  LPOINT : NBRE DE MOTS DU TABLEAU POINT
C  NOREF  : NUMEROS DE REFERENCE DES ARETES
C  NDSM   : NBRE DES SECONDS MEMBRES
C  PARAMETRES RESULTATS:
C   BE    : TABLEAU DU SECOND MEMBRE , BE(NDSM,58)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: S. FAYOLLE                    1986
C ....................................................................
      DOUBLE PRECISION DELTA,A(58,108),TAB(300),T1,AUX(10,108)
      DOUBLE PRECISION SURM,SURF,ARETE,POINT,BE,DM,ARET1(240)
      DIMENSION BE(NDSM,*),SURM(*),SURF(NDSM,*),POINT(NDSM,*),
     +          NOTEL(*),ARETE(NDSM,*),X(*),Y(*),Z(*),M(*),NOREF(*),
     +          XX(3),YY(3),ZZ(3),DM(*),NOREF1(3)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/THELA0/INDICV,INDICS,INDICE,INDICP,NW1(8),DELTA,NW2(436),
     +              T1(3,3),CSI(3),ETA(3),NW3(550)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=NDSM*58*NBREMO
      NSTOC=-1
      IF(NOCAL-1)1,1,2
    1 NINDI=2
      LSURM=9*NBREMO
      LSURF=NDSM*6*NBREMO
      LARETE=NDSM*8*NBREMO
      LPOINT=NDSM*9*NBREMO
      RETURN
    2 CONTINUE
C
      CALL AZEROD(58,108,1,A)
      CALL AZEROD(300,1,1,TAB)
      CALL AZEROD(NDSM,58,1,BE)
      CALL AZEROD(10,108,1,AUX)
      CALL AZEROD(240,1,1,ARET1)
C
      XX(1) = X(6)
      XX(2) = X(1)
      XX(3) = X(5)
      YY(1) = Y(6)
      YY(2) = Y(1)
      YY(3) = Y(5)
      ZZ(1) = Z(6)
      ZZ(2) = Z(1)
      ZZ(3) = Z(5)
      NOREF1(1) = NOREF(6)
      NOREF1(2) = 0
      NOREF1(3) = NOREF(5)
      LSURM1 = 4*NBREMO
      LSURF1 = 3*NBREMO
      LARET1 = 12*NBREMO
      DO 3 I=1,NDSM
       DO 3 J=1,4
         ARET1(J+12*(I-1))=ARETE(I,20+J)
         ARET1(J+4+12*(I-1))=0.D0
         ARET1(J+8+12*(I-1))=ARETE(I,16+J)
    3 CONTINUE
      CALL ESCPH1 (M,M,NOCAL,NOTEL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,
     +             ZZ,SURM,LSURM1,SURF,LSURF1,ARET1,LARET1,
     +             POINT,LPOINT,NOREF1,NDSM,TAB,NFPOBA,LCPT)
      INDICS = 0
      INDICE = 0
      DO 4 I=1,NDSM
        DO 4 J=1,27
          AUX(I,J)=TAB(J+27*(I-1))
    4 CONTINUE
C
      XX(1) = X(1)
      XX(2) = X(2)
      XX(3) = X(5)
      YY(1) = Y(1)
      YY(2) = Y(2)
      YY(3) = Y(5)
      ZZ(1) = Z(1)
      ZZ(2) = Z(2)
      ZZ(3) = Z(5)
      NOREF1(1) = NOREF(1)
      NOREF1(2) = 0
      NOREF1(3) = 0
      DO 5 I=1,NDSM
        DO 5 J=1,4
          ARET1(J+12*(I-1))=ARETE(I,J)
          ARET1(J+4+12*(I-1))=0.D0
          ARET1(J+8+12*(I-1))=0.D0
    5 CONTINUE
      CALL ESCPH1 (M,M,NOCAL,NOTEL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,
     +             ZZ,SURM,LSURM1,SURF,LSURF1,ARET1,LARET1,POINT,
     +             LPOINT,NOREF1,NDSM,TAB,NFPOBA,LCPT)
      INDICS = 0
      INDICE = 0
      DO 6 I=1,NDSM
        DO 6 J=1,27
          AUX(I,J+27)=TAB(J+27*(I-1))
    6 CONTINUE
C
      XX(1) = X(5)
      XX(2) = X(2)
      XX(3) = X(4)
      YY(1) = Y(5)
      YY(2) = Y(2)
      YY(3) = Y(4)
      ZZ(1) = Z(5)
      ZZ(2) = Z(2)
      ZZ(3) = Z(4)
      NOREF1(1) = 0
      NOREF1(2) = 0
      NOREF1(3) = NOREF(4)
      DO 7 I=1,NDSM
        DO 7 J=1,4
          ARET1(J+12*(I-1))=0.D0
          ARET1(J+4+12*(I-1))=0.D0
          ARET1(J+8+12*(I-1))=ARETE(I,J+12)
    7 CONTINUE
      CALL ESCPH1 (M,M,NOCAL,NOTEL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,
     +             ZZ,SURM(5),LSURM1,SURF(NDSM,4),LSURF1,ARET1,LARET1,
     +             POINT,LPOINT,NOREF1,NDSM,TAB,NFPOBA,LCPT)
      INDICS = 0
      INDICE = 0
      DO 8 I=1,NDSM
        DO 8 J=1,27
          AUX(I,J+54)=TAB(J+27*(I-1))
    8 CONTINUE
C
      XX(1) = X(2)
      XX(2) = X(3)
      XX(3) = X(4)
      YY(1) = Y(2)
      YY(2) = Y(3)
      YY(3) = Y(4)
      ZZ(1) = Z(2)
      ZZ(2) = Z(3)
      ZZ(3) = Z(4)
      NOREF1(1) = NOREF(2)
      NOREF1(2) = NOREF(3)
      NOREF1(3) = 0
      DO 9 I=1,NDSM
        DO 9 J=1,4
          ARET1(J+12*(I-1))=ARETE(I,J+4)
          ARET1(J+4+12*(I-1))=ARETE(I,J+8)
          ARET1(J+8+12*(I-1))=0.D0
    9 CONTINUE
      CALL ESCPH1 (M,M,NOCAL,NOTEL,NMMAS1,NTYTA,NINDI,NSTOC,XX,YY,
     +             ZZ,SURM(5),LSURM1,SURF(NDSM,4),LSURF1,ARET1,LARET1,
     +             POINT,LPOINT,NOREF1,NDSM,TAB,NFPOBA,LCPT)
      INDICS = 0
      INDICE = 0
      DO 10 I=1,NDSM
        DO 10 J=1,27
          AUX(I,J+81)=TAB(J+27*(I-1))
   10 CONTINUE
C
      J=10
      DO 11 I=1,9
        A(I,J)=1.D0
        A(I,J+18)=1.D0
        J=J+1
   11 CONTINUE
      J=37
      DO 12 I=10,16
        A(I,J)=1.D0
        A(I,J+27)=1.D0
        A(I,J+45)=1.D0
        J=J+1
   12 CONTINUE
      J=44
      DO 13 I=17,18
        A(I,J)=1.D0
        J=J+1
   13 CONTINUE
      J=71
      DO 14 I=19,20
        A(I,J)=1.D0
        A(I,J+18)=1.D0
        J=J+1
   14 CONTINUE
      J=91
      DO 15 I=21,29
        A(I,J)=1.D0
        J=J+1
   15 CONTINUE
      J=73
      DO 16 I=30,38
        A(I,J)=1.D0
        A(I,J+27)=1.D0
        J=J+1
   16 CONTINUE
      J=19
      DO 17 I=39,45
        A(I,J)=1.D0
        A(I,J+27)=1.D0
        A(I,J+36)=1.D0
        J=J+1
   17 CONTINUE
      J=26
      DO 18 I=46,47
        A(I,J)=1.D0
        A(I,J+27)=1.D0
        J=J+1
   18 CONTINUE
      J=62
      DO 19 I=48,49
        A(I,J)=1.D0
        J=J+1
   19 CONTINUE
      J=1
      DO 20 I=50,58
        A(I,J)=1.D0
        J=J+1
   20 CONTINUE
C
      DO 23 J = 1,58
        DO 22 I = 1 , NDSM
          S = 0.D0
          DO 21 K = 1 , 108
            S = S + AUX(I,K) * A(J,K)
   21     CONTINUE
          BE(I,J) = S
   22   CONTINUE
   23 CONTINUE
C
      END
