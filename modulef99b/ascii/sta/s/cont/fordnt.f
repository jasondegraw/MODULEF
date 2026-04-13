      SUBROUTINE FORDNT (NNCV,TRIGOG,NBNZA,TVCU,NBORD,PAS,IDNF,XMU,
     .                   NTYP,COOR,UNT,RESF)
C
C***********************************************************************
C     BUT : CALCUL DES FORCES ET DENSITES DE FORCES NORMALES ET TAN-
C           GENTIELLES, A PARTIR DES RESIDUS, POUR LES NOEUDS DE
C           CONTACT (PAS DU MAILLAGE OBLIGATOIREMENT FIXE SUR CHAQUE
C           PORTION DE FRONTIERE DE CONTACT).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          AXISYM,CDFROT,CDUNS,CDUNS0
      INTEGER          DEB(2),FIN,IDNF(2,*),NBNZA(2,*),NBORD(2,*),
     .                 NNCV(2,*),NOEUD(2),NTYP(NTDL,2),SIGNE(2),ZONE
C      INTEGER DEBUT   
      REAL             PAS(*)
      DOUBLE PRECISION ANG(2),COOR(2,NOE),RESF(NTDL),TRIGOG(4,*),
     .                 TVCU(*),UNT(NTDL),XMU(*)
      DOUBLE PRECISION C,D,DPI,FN,FT,H,PH,PHIN,PHIT,PI,S,SG,SOMDN,SOMDT,
     .                 SOMFN,SOMFT,UNR
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1(2),NBZCS,NBZC,CTFPA2,NBNC,
     .                 CTFPA3(7)
      COMMON /CTFLOG/  CTFLO1,AXISYM,CDUNS,CTFLO2,CDFROT,CTFLO3(10)
C
 1000 FORMAT (I15,7D14.4)
C
      IW     = IINFO ('I')
      CDUNS0 = CDUNS
      SOMDN  = 0.D0
      SOMDT  = 0.D0
      SOMFN  = 0.D0
      SOMFT  = 0.D0
C
      WRITE (IW,'(///8X,72(1H+)/8X,''* DEPLACEMENTS, FORCES ET DENSITES 
     . DE FORCES EXPRIMES EN REPERES LOCAUX (NORMALE,TANGENTE)''/10X,''A
     . PARTIR DES RESIDUS, POUR LES NOEUDS DE CONTACT'')')
*
      PI  = DACOS (-1.D0)
      DPI = 2.D0*PI
      UNR = PI/180.D0
      IF (CDUNS)  THEN
         IFIN = NBZCS-1
         IPAS = 2
      ELSE
         IFIN = NBZC
         IPAS = 1
      END IF
*
C      DEBUT  = 1
    1 FIN    = 0
      DO 5 ZONE=1,IFIN,IPAS
      DEB(1) = FIN
      NBNDZ  = NBNZA(1,ZONE)
      FIN    = FIN+IPAS*NBNDZ
      IF (NBNDZ.GT.0)  THEN
         INDEX = 0
         H     = DBLE (PAS(ZONE))
         PH    = PI*H
         NOEUD(1) = NNCV  (1,DEB(1)+1)
         ANG  (1) = TRIGOG(1,ZONE)
         SIGNE(1) = NBORD (1,ZONE)
         NREF1    = IABS (NNCV(2,DEB(1)+1))
         SG = 1.D0
         IF (CDUNS)  THEN
            DEB(2)   = DEB(1)+NBNDZ
            NOEUD(2) = NNCV(1,DEB(2)+1)
            ANG  (2) = TRIGOG(1,ZONE+1)
            SIGNE(2) = NBORD (1,ZONE+1)
            NREF2    = IABS (NNCV(2,FIN))
*
            WRITE (IW,'(/10X,''ZONES VIS A VIS REFERENCES'',I3,''  ET'',
     .I3,''  (LES NOEUDS SONT DECRITS PAR COUPLES DE VIS A VIS)'')')
     .      NREF1,NREF2
*
         ELSE
            WRITE (IW,'(/10X,''ZONE REFERENCE'',I3)')  NREF1
         END IF
         WRITE (IW,'(10X,''NOEUD   ANGLE'',7(1H-),''  DEPLACEMENT'',15(1
     .H-),''  FORCE'',21(1H-),''  DENSITE DE FORCE'',10(1H-)/32X,''NORMA
     .L        TANGENTIEL    NORMALE       TANGENTIELLE  NORMALE       T
     .ANGENTIELLE'')')
*
*                    NOEUDS EXTREMES DE LA ZONE
*
    2    D = H
         DO 3 I=1,IPAS
         IF (AXISYM)  THEN
            IF (SIGNE(I).GT.0)  THEN
               D = DPI*H*COOR(1,NOEUD(I))
            ELSE
               D = PH*(COOR(1,NOEUD(I))+SG*H*DSIN (UNR*ANG(I))/3.D0)
            END IF
         ELSE
            IF (SIGNE(I).LT.0)   D = .5D0*H
         END IF
         IEQ2  = 2*NOEUD(I)
         IEQ1  = IEQ2-1
         FN    = RESF(IEQ1)
         FT    = RESF(IEQ2)
         PHIN  = FN/D
         PHIT  = FT/D
         SOMDN = SOMDN+PHIN
         SOMDT = SOMDT+PHIT
         SOMFN = SOMFN+FN
         SOMFT = SOMFT+FT
*
    3    WRITE (IW,1000)  NOEUD(I),ANG(I),UNT(IEQ1),UNT(IEQ2),
     .                    FN,FT,PHIN,PHIT
*
         IF (INDEX.EQ.1)  GO TO 5
         IF (NBNDZ.EQ.1)  GO TO 5
*
*                    NOEUDS COURANTS
*
         D = H
         DO 4 J=2,NBNDZ-1
         NOEUD(1) = NNCV(1,DEB(1)+J)
         IF (CDUNS)  NOEUD(2) = NNCV(1,DEB(2)+J)
         DO 4 I=1,IPAS
         IF (AXISYM)  D = DPI*H*COOR(1,NOEUD(I))
         IEQ2  = 2*NOEUD(I)
         IEQ1  = IEQ2-1
         FN    = RESF(IEQ1)
         FT    = RESF(IEQ2)
         PHIN  = FN/D
         PHIT  = FT/D
         SOMDN = SOMDN+PHIN
         SOMDT = SOMDT+PHIT
         SOMFN = SOMFN+FN
         SOMFT = SOMFT+FT
    4    WRITE (IW,1000)  NOEUD(I),ANG(I),UNT(IEQ1),UNT(IEQ2),
     .                    FN,FT,PHIN,PHIT
*
*                    RETOUR POUR LES NOEUDS EXTREMES
*
         INDEX = 1
         NOEUD(1) = NNCV (1,DEB(1)+NBNDZ)
         SIGNE(1) = NBORD(2,ZONE)
         IF (CDUNS)  THEN
            NOEUD(2) = NNCV (1,FIN)
            SIGNE(2) = NBORD(2,ZONE+1)
         END IF
         SG = -1.D0
         GO TO 2
      END IF
    5 CONTINUE
C
C - - RETOUR QUAND EXISTENT DES ZONES DE CONTACT UNILATERAL EN PLUS DES
C - - ZONES DE CONTACT DE DEUX SOLIDES
C
      IF (CDUNS .AND. NBZC.GT.NBZCS)  THEN
         CDUNS = .FALSE.
C         DEBUT = NBZCS+1
         IFIN  = NBZC
         IPAS  = 1
         GO TO 1
      END IF
C
      CDUNS = CDUNS0
C
C - - IMPRESSION DES SOMMES DES FORCES ET DES DENSITES NORMALES
C
      WRITE (IW,'(//10X,''SOMME DES FORCES NORMALES        :'',E14.5/10X
     .,''SOMME DES FORCES TANGENTIELLES   :'',E14.5/10X,''SOMME DES DENS
     .ITES NORMALES      :'',E14.5/10X,''SOMME DES DENSITES TANGENTIELLE
     .S :'',E14.5)')
     .       SNGL (SOMFN),SNGL (SOMFT),SNGL (SOMDN),SNGL (SOMDT)
C
      END
