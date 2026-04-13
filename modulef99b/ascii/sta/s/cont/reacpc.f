      SUBROUTINE REACPC (A1,U3,F1,IC,NTYP,IDNF,XMU,GI,G)
C
C=======================================================================
C     BUT : REACTUALISATIONS DES SEUILS DE GLISSEMENT EN PROFIL
C           CONDENSE.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          CDUNS
      INTEGER          IC(NBNS,2),IDNF(2,NBNF),NTYP(NTDL,2)
      REAL             A1(NBNS,NBNS),F1(NBNS),U3(NBNS)
      DOUBLE PRECISION C0,G(NBNF),GI(NBNF),XMU(NBZF)
      COMMON /CTFPAR/  NTDL,CTFPA1(5),NBZF,CTFPA2,NBNF,CTFPA3,NBNS,
     .                 CTFPA4(4)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(12)
C
      IF (CDUNS)  THEN
         IEQ = 0
         DO 3 IFR=1,NBNF
         GI(IFR) = G(IFR)
         C0      = 0.
    1    IEQ     = IEQ + 1
         IEQ1    = IC(IEQ,1)
         IF (NTYP(IEQ1,1).EQ.4)  THEN
            IEQ2 = IEQ - 1
            JS   = IC(IEQ2,2)
            IEQ1 = IC(IEQ2,1)
            IEQS = IC(  JS,1)
            IF (IEQS.LT.IEQ1)  IEQ2 = JS
            DO 2 J=1,NBNS
    2       C0     = C0 + A1(IEQ2,J)*U3(J)
         ELSE
            GOTO 1
         END IF
    3    G(IFR) = XMU(IDNF(2,IFR))*DBLE (ABS (C0-F1(IEQ2)))
      ELSE
         IEQ = 0
         DO 6 IFR=1,NBNF
         GI(IFR) = G(IFR)
         C0      = 0.
    4    IEQ     = IEQ + 1
         IEQ1    = IC(IEQ,1)
         IF (NTYP(IEQ1,1).EQ.4)  THEN
            IEQ2 = IEQ - 1
            DO 5 J=1,NBNS
    5       C0      = C0 + A1(IEQ2,J)*U3(J)
         ELSE
            GOTO 4
         END IF
    6    G(IFR)  = XMU(IDNF(2,IFR))*DBLE (ABS (C0-F1(IEQ2)))
      END IF
C
      END
