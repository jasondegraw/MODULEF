      SUBROUTINE IMCT3C (CTF2,NNCV,TRIGOG,NBNZA,IDNC,TVCU,NBORD,PAS,
     .                   IDNF,XMU,G,ITRAV,RTRAV,VCULOC,IMPR,EUXENE)
C
C***********************************************************************
C     BUT : IMPRESSION DES TABLEAUX CTF3 (NNCV), CTF4 (TRIGOG) ET CTF5
C           (NBNZA) DE LA S.D. CTFR.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*11     TXT
      LOGICAL          ACTGFR,CDFROT,CDUNS,EUXENE
      INTEGER          CTF2(12),DEB,FIN,IDNC(2,*),IDNF(2,*),ITRAV(*),
     .                 NBORD(2,*),NNCV(2,*),NBNZA(2,*),ZONE
      REAL             PAS(*),RTRAV(*),VCULOC(*)
      DOUBLE PRECISION G(*),TVCU(*),TRIGOG(4,*),XMU(*)
C
      NBNC   = CTF2(1)
      NBZC   = CTF2(2)
      NBZCS  = CTF2(3)
      NBNF   = CTF2(4)
      NBZF   = CTF2(5)
      ACTGFR = .FALSE.
      IF (CTF2(8).EQ.1)  ACTGFR = .TRUE.
      CDFROT = .FALSE.
      IF (CTF2(7).EQ.1)  CDFROT = .TRUE.
      CDUNS  = .FALSE.
      IF (CTF2(6).EQ.1)  CDUNS  = .TRUE.
C
      IMPRIM = IINFO ('I')
      IF (CDFROT)  THEN
         WRITE (IMPRIM,'(/'' TABLEAUX  C T F 3  A  C T F C''/1X,29(''-''
     .)/''  DESCRIPTION DES ZONES FRONTIERES DE CONTACT ET FROTTEMENT'')
     .')
      ELSE
         WRITE (IMPRIM,'(/'' TABLEAUX  C O F 3  A  C O F 9''/1X,29(''-''
     .)/''  DESCRIPTION DES ZONES FRONTIERES DE CONTACT'')
     .')
      END IF
C
      FIN  = 0
      FINF = 0
      DO 10 ZONE=1,NBZC
      NBNDZ  = NBNZA(1,ZONE)
      DEB    = FIN+1
      FIN    = FIN+NBNDZ
      NUREFZ = NNCV(2,DEB)
      WRITE (IMPRIM,'(//'' ZONE'',I3,''  DE NUMERO DE REFERENCE'',I15/10
     .X,''ANGLE (OX,N) EN DEGRES'',D15.3/10X,''NOMBRE DE NOEUDS'',I21)')
     .       ZONE,NUREFZ,TRIGOG(1,ZONE),NBNDZ
      IF (IMPR.GT.6)  THEN
         WRITE (IMPRIM,'(10X,''LISTE DE CES NOEUDS :''/(10X,11I6))')
     .          (NNCV(1,I),I=DEB,FIN)
         WRITE (IMPRIM,'(/)')
      END IF
*
      WRITE (IMPRIM,'(10X,''PAS DU MAILLAGE'',E22.5)')  PAS(ZONE)
*
      DO 2 I=DEB,FIN
      NOD = NNCV(1,I)
      DO 1 J=1,NBNC
      IF (IDNC(1,J).EQ.NOD)  THEN
         RTRAV(I) = SNGL (TVCU(J))
         GO TO 2
      END IF
    1 CONTINUE
    2 CONTINUE
      NBGR      = 1
      VCU       = RTRAV(DEB)
      VCULOC(1) = VCU
      NBNOD     = 1
      DO 3 I=DEB+1,FIN
      NBNOD = NBNOD + 1
      IF (ABS (RTRAV(I)-VCU) .GT. 1.E-8)  THEN
         ITRAV(NBGR)  = NBNOD -1
         NBGR         = NBGR+1
         VCU          = RTRAV(I)
         VCULOC(NBGR) = VCU
         NBNOD        = 1
      END IF
    3 CONTINUE
      ITRAV(NBGR) = NBNOD
      IF (NBGR.EQ.1)  THEN
         WRITE (IMPRIM,'(10X,''LIMITE VCU ADMISE POUR LES DEPLACEMENTS N
     .ORMAUX'',E15.5)')   VCU
      ELSE
         WRITE (IMPRIM,'(10X,''NOMBRE DE LIMITES VCU ADMISES POUR LES DE
     .PLACEMENTS NORMAUX'',I3)')  NBGR
         IFIN = DEB - 1
         DO 4 I=1,NBGR
         IDEB = IFIN + 1
         IFIN = IFIN + ITRAV(I)
         WRITE (IMPRIM,'(10X,''LIMITE'',I3,''  DU NOEUD'',I6,''  AU NOEU
     .D'',I6,''  VCU '',E15.5)')  I,NNCV(1,IDEB),NNCV(1,IFIN),VCULOC(I)
    4    CONTINUE
      END IF
*
      TXT = 'DE BORD'
      IF (NBORD(1,ZONE).GT.0)  TXT = 'NON DE BORD'
      WRITE (IMPRIM,'(10X,''PREMIER NOEUD DE LA ZONE :'',I6,''  NOEUD ''
     .,A)')   NNCV(1,DEB),TXT
      TXT = 'DE BORD'
      IF (NBORD(2,ZONE).GT.0)  TXT = 'NON DE BORD'
      WRITE (IMPRIM,'(10X,''DERNIER NOEUD DE LA ZONE :'',I6,''  NOEUD ''
     .,A)')   NNCV(1,FIN),TXT
C
      IF (CDFROT)  THEN
         NBNDZF = NBNZA(2,ZONE)
         IF (NBNDZF.GT.0)  THEN
            DEBF = FINF+1
            FINF = DEBF+NBNDZF
            KK = 0
            DO 6 I=DEB,FIN
            NOD = NNCV(1,I)
            DO 5 J=1,NBNF
            IF (IDNF(1,J).EQ.NOD)  THEN
               JJ = J
               IF (EUXENE)  JJ = 2*NOD
               KK = KK+1
               ITRAV(KK) = NOD
               RTRAV(KK) = SNGL (G(JJ))
               GO TO 6
            END IF
    5       CONTINUE
    6       CONTINUE
            INDIC = 0
            DO 7 I=1,NBNDZF
            IF (ABS (RTRAV(I)).GT.1.E-8)  THEN
               INDIC = 1
               GO TO 8
            END IF
    7       CONTINUE
    8       IF (ACTGFR)  THEN
               WRITE (IMPRIM,'(/10X,''FROTTEMENT DE COULOMB'')')
            ELSE
               WRITE (IMPRIM,'(/10X,''FROTTEMENT DE TRESCA'')')
            END IF
            WRITE (IMPRIM,'(10X,''COEFFICIENT DE FROTTEMENT'',E12.4)')
     .             XMU(ZONE)
*
            IF (INDIC.EQ.1 .AND. IMPR.GT.6)  WRITE (IMPRIM,'(/10X,''SEUI
     .LS DE GLISSEMENT :''/(10X,4E15.5))')  (RTRAV(I),I=1,NBNDZF)
*
            IF (NBNDZF.LT.NBNDZ) THEN
               DO 9 I=DEB,FIN
               IF (NNCV(2,I).LT.0)  THEN
                  WRITE (IMPRIM,'(/10X,''LE NOEUD DE CONTACT'',I6, ''  N
     .''''EST PAS DE FROTTEMENT'')')  NNCV(1,I)
               END IF
    9          CONTINUE
            END IF
         END IF
      END IF
   10 CONTINUE
C
      END
