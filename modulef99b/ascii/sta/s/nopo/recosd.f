      SUBROUTINE RECOSD(M,EPS,NDSD,NFCOOR,NICOOR,ICCOOR,ISAUV,NFSAUV,ND)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  ET CONSTRUCTION DE LA  FRONTIERE INTERNE  DE PLUSIEURS
C  ---    MAILLAGES A PARTIR DES SD COOR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M          : LE SUPER TABLEAU
C  EPS        : PRECISION RELATIVE POUR LA COMPARAISON DES SOMMETS
C  NDSD       : NOMBRE DE SOUS-DOMAINES
C  NFCOOR     : NFCOOR(NDSD) LES SD COOR DES NDSD SOUS-DOMAINES
C  ICCOOR     : ICCOOR(NDSD) ADRESSE DU TAB DE SAUVEGARDE DE LA SD
C  ISAUV      : TAB DESCRIPTIF DES TABLEAUX DU FICHIER DE SAUVEGARDE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR :  MARINA VIDRASCU  INRIA  1987
C ....................................................................
      CHARACTER*4 CHAR4,NUMALP*1
      CHARACTER*80 KINFO,NTITRE,NOMFIC
      DIMENSION M(*),NZCOOR(16),ISAUV(3,4)
      DIMENSION NFCOOR(NDSD),ICCOOR(NDSD),NICOOR(NDSD)
      COMMON /ALCOOR/ NECOOR,NCOO0,IACOO0,LCOO0,NCOO1,IACOO1,LCOO1,
     &                       NCOO2,IACOO2,LCOO2,NCOO3,IACOO3,LCOO3,
     &                       NCOO4,IACOO4,LCOO4
      EQUIVALENCE (NECOOR,NZCOOR(1))
  100 FORMAT(1X,78('&'),/,' MODULE RECOSD : ',A)
  900 FORMAT(' FIN DU MODULE RECOSD',/,1X,78('&'))
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
      NTITRE = KINFO('TITRE')
C
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,100) NTITRE
C     -------------------------------------------------------
C     ---        RESTAURATION DES S.D.E.                  ---
C     -------------------------------------------------------
C     ---
      ITOT = 0
      IMAX = 0
C
C     ADRE(2*NDSD+1) AVEC
C          ADRE(1:NDSD)            : ADRESSE DU TAB DE TRAVAIL DU S.D I
C          ADRE(NDSD+1:2*NDSD+1)   : NOMBRE DE POINTS DU S.D I
C     TABLEAU DE TRAVAIL IFR(NP)
C                IFR(I) = 0 NOEUD INTERIEUR
C                IFR(I) = NUMERO GLOBAL SUR FRONTIERE INTERNE
      CALL READRE(1,'ADRE',IAFIC,2*NDSD+1,M,N)
      CALL READRE(1,'NFRO',IANFRO,NDSD+1,M,N)
      M(IANFRO) = 0
      IAPOI    = IAFIC+NDSD
      M(IAPOI) = 0
C     --------
C     NFRO(1:NDSD+1) : NOMBRE DE POINTS DU S.D I SUR FRONT INTERNE
      DO 1 I = 1,NDSD
         CALL SDREST(M,'COOR',NFCOOR(I),NICOOR(I),NZCOOR,16,N1,
     &               ICCOOR(I))
         NP            = M( M(ICCOOR(I)+8) +3 )
         M(IAPOI+I)    = NP + M(IAPOI+I-1)
         M(IANFRO+I)   = 0
         ITOT          = ITOT + NP
         IMAX          = MAX (NP ,IMAX)
         CALL READRE(1,'IFR'//NUMALP(I),M(IAFIC+I-1),NP,M,N)
         IAT           = M(IAFIC+I-1)
         DO 1 J = 1,NP
            M(IAT+J-1) = 0
  1   CONTINUE
      NDIM             = M( M(ICCOOR(1)+8) + 2)
      CALL READRE(1,'P1  ',IAP1,ITOT,M,N)
      CALL READRE(1,'P2  ',IAP2,IMAX,M,N)
      CALL READRE(2,'TOTC',IATOT,ITOT*NDIM,M,N)
      NP1 = M(IAPOI+1)
      IF (NFCOOR(1) .GT. 0) THEN
         READ(NFCOOR(1)) LE,(M(IATOT+I-1) ,I = 1,LE)
      ELSE
         CALL TRTATA(M(M(ICCOOR(1)+14)),M(IATOT),NP1*NDIM)
      END IF
      IATC  = IATOT +  NP1*NDIM
      NDS   = 1
      IGLOB = 0
      DO 2 I = 2,NDSD
         NP2 = M(IAPOI+I) - M(IAPOI+I-1)
C        METTRE LES COORDONNEES DU I-EME DOMAINE DANS LE TABLEAU TOT
         IF (NFCOOR(I) .GT. 0) THEN
            READ(NFCOOR(I)) LE,(M( M(ICCOOR(I)+14)+K-1) ,K = 1,LE)
         ELSE
            CALL TRTATA(M(M(ICCOOR(I)+14)),M(IATC),NP2*NDIM)
         END IF
C
C        ---- TROUVER LES POINTS COMMUNS ----
         CALL READRE(1,'HCD ',IAHCD,ITOT,M,N)
         CALL RCPNTS(NDIM,M(IATOT),NP1,M(IATC),NP2,M(IAP1),M(IAP2),EPS,
     &               M(IAHCD),ITOT,NBPOC)
         IF (NBPOC .NE. 0) THEN
           DO 3 K = 1,NP2
C            LE K -EME POINT DU SOUS-DOMAINE I EST SUR LA FRONTIERE
C            INTERNE
             NUM = M(IAP2+K-1)
             IF ( NUM .NE. 0) THEN
               M(IANFRO+I) = M(IANFRO+I)+1
C              DETERMINER LE NUMERO DU S-D ET CELUI DU NOEUD
               IF (NUM.LE.M(IAPOI+NDS-1) .OR. NUM.GT.M(IAPOI+NDS)) THEN
                  DO 4 J = 1,I
                    IF(NUM.GT.M(IAPOI+J-1) .AND. NUM.LE.M(IAPOI+J))THEN
                       NDS = J
                       GO TO 5
                    END IF
 4                CONTINUE
                  WRITE(IMPRIM,200)  NUM
200               FORMAT(' ERREUR RECOSD :',I4)
               END IF
 5             NPNSD = NUM - M(IAPOI+NDS-1)
               IF (M(M(IAFIC+NDS-1) +NPNSD-1).NE. 0) THEN
                  M(M(IAFIC+I-1) +K-1) =  M(M(IAFIC+NDS-1) +NPNSD-1)
               ELSE
                  IGLOB                      = IGLOB + 1
                  M(IANFRO+NDS)              = M(IANFRO+NDS)+1
                  M(M(IAFIC+I-1) +K-1)       = IGLOB
                  M(M(IAFIC+NDS-1) +NPNSD-1) = IGLOB
               END IF
             END IF
  3        CONTINUE
         END IF
         IATC = IATC + NP2*NDIM
         NP1  = NP1 + NP2
  2   CONTINUE
C
C     CALCUL DE LA TAILLE DU TABLEAU DECRIVANT LA FRONTIERE INTERNE
C
      DO 6 I = 1,NDSD
         M(IANFRO+I) = ND*M(IANFRO+I) + M(IANFRO+I-1)
  6   CONTINUE
      IGLOB = IGLOB *ND
      LFRON = M(IANFRO+NDSD)
      CALL READRE(1,'FRON',IAFRON,LFRON*2,M,N)
      IAF = IAFRON
      IDEP = 0
      DO 7 I = 1,NDSD
         NP   = M(IAPOI+I) - M(IAPOI+I-1)
         IAF  = IAF+IDEP
         IDEP = M(IANFRO+I)- M(IANFRO+I-1)
         DO 7 K = 1,NP
            IF (M(M(IAFIC+I-1)+K-1) .NE. 0) THEN
               K2  = (K-1)*ND
               K2G = (M(M(IAFIC+I-1)+K-1)-1)*ND
               DO 8 K1 = 1,ND
                  M(IAF)       = K2  + K1
                  M(IAF+IDEP)  = K2G + K1
                  IAF          = IAF + 1
  8            CONTINUE
            END IF
  7   CONTINUE
      LGEN = 6
      CALL READRE(1,'DGEN',IAGEN,LGEN,M,N)
      M(IAGEN)    = NDSD
      M(IAGEN+1)  = IGLOB
      M(IAGEN+2)  = LFRON
      M(IAGEN+3)  = 0
      M(IAGEN+4)  = NDIM
      M(IAGEN+5)  = ND
C
C     SAUVEGARDE SUR FICHIER DU DESCRIPTEUR DES S.D
C
C      IECOEF = 0
C      LCOEF  = 1
      ISAUV(1,1) = 1
      ISAUV(2,1) = IAGEN
      ISAUV(3,1) = LGEN
      ISAUV(1,2) = 1
      ISAUV(2,2) = IANFRO
      ISAUV(3,2) = NDSD+1
      ISAUV(1,3) = 1
      ISAUV(2,3) = IAFRON
      ISAUV(3,3) = 2*LFRON
      ISAUV(1,4) = 0
      ISAUV(2,4) = 0
      ISAUV(3,4) = 0
      IF (NFSAUV .GT. 0) THEN
         IELECT     = 2
         CALL LECFIC(M,NFSAUV, ISAUV,IELECT)
      END IF
      WRITE(IMPRIM,900)
      END
