      SUBROUTINE GSSRPR (M,A,MAXA,LIMLIG,LIMCOL,UNT,SMCL,SM,RES,NTYP,
     .                     TVCU,IDNF,XMU,G,GI,W)
C
C***********************************************************************
C     BUT : RESOLUTION DU SYSTEME LINEAIRE PAR LA METHODE DE
C           GAUSS-SEIDEL SURRELAXEE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          GSSUR,PROF
      INTEGER          IDNF(2,*),LIMCOL(*),M(*),MAXA(*),LIMLIG(*),
     .                 NTYP(NTDL,2)
      DOUBLE PRECISION A(*),G(*),GI(*),RES(NTDL),SM(NTDL),SMCL(NTDL),
     .                 TVCU(*),UNT(NTDL),W(NTDL),XMU(*)
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFLOG/  PROF,CTFLO1(7),GSSUR,CTFLO2(6)
C
C - - RECHERCHE DU OMEGA OPTIMUM
C
      IF (GSSUR)  THEN
         CALL OPTOMG (M,A,MAXA,LIMLIG,LIMCOL,UNT,SMCL,SM,RES,NTYP,TVCU,
     .                  IDNF,XMU,G,GI,W)
         RETURN
      END IF
C
C - - RESOLUTION
C
      IF (PROF)  THEN
         CALL GSRPRD (M,A,MAXA,LIMLIG,LIMCOL,UNT,SMCL,SM,RES,NTYP,TVCU,
     .                  IDNF,XMU,G,GI,W)
      ELSE
         CALL GSRMOD (M,MAXA,LIMLIG,A,UNT,SMCL,SM,RES,NTYP,TVCU,
     .                  IDNF,XMU,G,GI,W)
      END IF
C
C - - IMPRESSION DU RESIDU FINAL
C
      CALL IMRESI (M,NTYP,RES,W,W(NTDL/2+1))
C
      END
