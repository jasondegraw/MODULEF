      SUBROUTINE GSSRPC (M,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SMCL,SM,RES,
     .                     NTYP,TVCU,IDNF,XMU,G,GI,A1,F1,U2,U3,TU3,
     .                     IC,G1,B1,C1,DEL,W)
C
C***********************************************************************
C     BUT : RESOLUTION DU SYSTEME LINEAIRE PAR LA METHODE DE
C           GAUSS-SEIDEL SURRELAXEE AVEC CONDENSATION DES EQUATIONS
C           DE CONTACT ET FROTTEMENT, POUR UN STOCKAGE PROFIL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR,AITKEN,CDUNS,GSSUR
      INTEGER          IC(NBNS,2),IDNF(2,*),LIMCOL(NTDL),LIMLIG(NTDL),
     .                 M(*),MUA4(NTDL+1),NTYP(NTDL,2)
      REAL             A1(NBNS,NBNS),F1(NBNS),G1(NBNS,NBNS),TU3(NBNS),
     .                 U3(NBNS)
      DOUBLE PRECISION B1(NBNS,NTDL),C1(NTDL,NBNS),DEL(*),G(*),GI(*),
     .                 MUA5(*),RES(NTDL),SM(NTDL),SMCL(NTDL),TVCU(*),
     .                 UNT(NTDL),U2(NTDL),W(NTDL),XMU(*)
      COMMON /CTFPAR/  NTDL,CTFPA1(9),NBNS,CTFPA2(4)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(5),GSSUR,CTFLO3,AITKEN,
     .                 CTFLO4(4)
C
C - - CONDENSATION ET EVENTUEL CHANGEMENT DE VARIABLE
C
      IW = IINFO('I')
      CALL PRERES (M,MUA5,MUA4,LIMLIG,LIMCOL,NTYP,SMCL,
     .                          A1,F1,B1,C1,G1,IC,U2,W)
*
      IF (CDUNS)  CALL CHVDIR (NTYP,IC,A1,F1)
C
C - - RECHERCHE DU OMEGA OPTIMUM
C
      IF (GSSUR)  THEN
         CALL OPTMGC (M,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SM,SMCL,RES,NTYP,
     .                  TVCU,IDNF,XMU,G,GI,A1,F1,U2,U3,TU3,IC,C1,W)
         RETURN
      END IF
C
C - - RESOLUTION
C
      IF (.NOT.AITKEN)  THEN
         CALL GSRPCD (M,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SM,SMCL,RES,NTYP,
     .                  TVCU,IDNF,XMU,G,GI,A1,F1,U2,U3,TU3,IC,C1,W)
      ELSE
         INDICE = 1
         IF (INDICE.EQ.1)  THEN
            WRITE (IW,'(//''  %% RESOLUTION PAR LA METHODE DE CONDENSATI
     .ON ACCELEREE AITKEN NON IMPLEMENTEE...'')')
            CALL ARRET (310)
         END IF
C          CALL GSPACD (M,MUA5,MUA4,LIMLIG,LIMCOL,UNT,SM,SMCL,RES,NTYP,
C      .                TVCU,IDNF,XMU,G,GI,A1,F1,U2,U3,TU3,IC,C1,DEL,W)
      END IF
C
C - - IMPRESSION DU RESIDU FINAL
C
      CALL IMRESI (M,NTYP,RES,W,W(NTDL/2+1))
C
      END
