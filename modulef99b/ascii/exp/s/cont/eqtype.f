      SUBROUTINE EQTYPE (BDC3,BDC4,NNCV,NBNZA,IDNC,IDNF,NTYP)
C
C***********************************************************************
C     BUT : CONSTRUCTION DU TABLEAU NTYP(NTDL,2) D'IDENTIFICATION DES
C           DEGRES DE LIBERTE BLOQUES, DE CONTACT ET DE FROTTEMENT.
C
C     ARGUMENT DE SORTIE :
C     --------------------
C     NTYP   (NTDL,2), TABLEAU ENTIER D'IDENTIFICATION DES TYPES DES
C                      DEGRES DE LIBERTE IEQ (COMPTE TENU DES ROTATIONS
C                      LOCALES DE REPERES (N,T)) :
C                      - POUR LES EQUATIONS BLOQUEES A ZERO :
C                        NTYP(IEQ,1) =-1
C                        NTYP(IEQ,2) = 0
C                      - POUR LES EQUATIONS BLOQUEES A UN U(IEQ).NE.0 :
C                        NTYP(IEQ,1) =-2
C                        NTYP(IEQ,2) = 0
C                      - POUR LES EQUATIONS DE CONTACT SYMETRIQUE :
C                        NTYP(IEQ,1) = 2
C                        NTYP(IEQ,2) = 0
C                      - POUR LES EQUATIONS DE CONTACT TYPE CDUNS :
C                        NTYP(IEQ,1) = 3
C                        NTYP(IEQ,2) = IEQS, NUMERO DE L'EQUATION VIS A
C                                      VIS DE IEQ,
C                      - POUR LES EQUATIONS DE FROTTEMENT :
C                        NTYP(IEQ,1) = 4
C                        NTYP(IEQ,2) = IEQS, NUMERO DE L'EQUATION VIS A
C                                      VIS SI PAR AILLEURS CDUNS=VRAI.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR,CDFROT,CDUNIL,CDUNS,CLIMNN,MIXBLR
      INTEGER          BDC3(3,*),DEB1,DEB2,FINC,FINF,IDNC(2,*),
     .                 IDNF(2,*),NBNZA(2,*),NNCV(2,*),NTYP(NTDL,2),ZONE
      DOUBLE PRECISION BDC4(*)
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1,NB,NBZCS,CTFPA2(2),NBNC,NBNF,
     .                 CTFPA3(6)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CDUNIL,CDFROT,ACTGFR,MIXBLR,
     .                 CTFLO2(7),CLIMNN
C
C - - INITIALISATION DU TABLEAU NTYP
C
      CALL VTZERO (2*NTDL,NTYP)
C
C - - REPERAGE DES EQUATIONS BLOQUEES DANS NTYP
C - - AVEC EVENTUELLE PRISE EN COMPTE DES "NOEUDS MIXTES"
C
      DO 2 J=1,NB
      ND   = BDC3(2,J)
      IEQ0 = 2*(ND-1)
      IDL  = BDC3(3,J)
      IF (MIXBLR)  THEN
         DO 1 I=1,NBNC
         IF (NNCV(1,I).EQ.ND)  THEN
            IF (IDL.EQ.1)  THEN
               IDL = 2
            ELSE
               IDL = 1
            END IF
         END IF
    1    CONTINUE
      END IF
      IEQ = IEQ0+IDL
      NTYP(IEQ,1) = -1
      IF (CLIMNN)  THEN
         IF (DABS (BDC4(J)).GT.1.D-10)  NTYP(IEQ,1) = -2
      END IF
    2 CONTINUE
C
      IF (.NOT.CDUNIL)  RETURN
C
C - - POUR LE CONTACT, REPERAGE DES EQUATIONS CORRESPONDANTES
C
      DO 3 J=1,NBNC
      IEQ2 = 2*NNCV(1,J)
      IEQ1 = IEQ2-1
      IF (NTYP(IEQ1,1).EQ.0)  NTYP(IEQ1,1) = 2
      IF (NTYP(IEQ2,1).EQ.0)  NTYP(IEQ2,1) = 1
    3 CONTINUE
C
C - - REPERAGE DES EQUATIONS DE CONTACT DE TYPE CDUNS
C
      NBNVV = 0
      IF (CDUNS)  THEN
         DO 4 ZONE=1,NBZCS
    4    NBNVV=NBNVV+NBNZA(1,ZONE)
         DO 5 I=1,NBNVV
         IEQ1 = 2*NNCV(1,I)-1
         IF (NTYP(IEQ1,1).EQ.2)  NTYP(IEQ1,1) = 3
    5    CONTINUE
      END IF
C
C - - REPERAGE DES EQUATIONS DE FROTTEMENT
C
      IF (CDFROT)  THEN
         DO 6 I=1,NBNF
         IEQ2 = 2*IDNF(1,I)
         IF (NTYP(IEQ2,1).EQ.1)  NTYP(IEQ2,1) = 4
    6    CONTINUE
      END IF
C
C - - DANS LE CAS DU CONTACT DE DEUX SOLIDES DEFORMABLES (CDUNS),
C - - REPERAGE DES NUMEROS D'EQUATIONS VIS A VIS
C
      IF (CDUNS)  THEN
         FINC = 0
         DO 7 ZONE=1,NBZCS-1,2
         NBNDZ = NBNZA(1,ZONE)
         DEB1 = FINC
         DEB2 = DEB1+NBNDZ
         FINC = DEB2+NBNDZ
         DO 7 I=1,NBNDZ
         IEQA2 = 2*IDNC(1,DEB1+I)
         IEQA1 = IEQA2-1
         IEQB2 = 2*IDNC(1,DEB2+I)
         IEQB1 = IEQB2-1
         IF (NTYP(IEQA1,1).GT.0)  THEN
            NTYP(IEQA1,2) = IEQB1
            NTYP(IEQA2,2) = IEQB2
         END IF
         IF (NTYP(IEQB1,1).GT.0)  THEN
            NTYP(IEQB1,2) = IEQA1
            NTYP(IEQB2,2) = IEQA2
         END IF
    7    CONTINUE
      END IF
C
      END
