      SUBROUTINE TREMPL(M,IEMILI,IEFORC,NZMILI,NZFORC,LVECT,LSUP,
     %               NTYELM,NTYE,NCODE,LOTA,MMFR,NOTEL,NDSDE,NPRO,
     %               IAN,X,NPO,NDIM,ETRE,NAR,NTYPE,NPEL,INLOSM,
     %               FORCE,MILIEU)
      DIMENSION NZMILI(3,0:10),NZFORC(3,0:10)
      DIMENSION ETRE(*),M(*),LOTA(12,*),NAR(*),
     +          X(*),MMFR(4),NOTEL(*)
      EXTERNAL FORCE,MILIEU
C
C  REMPLIR LES TABLEAUX QUI CONTIENNENT LES CONSTANTES DU MATERIAU
C  ----------------------------------------------------------------
C        MISE A ZERO DE TOUS LES TABLEAUX
C
      NCOL = NTYELM + 1
      DO 10 K=1,12
         K1 = K - (K/4)*4
         IF ( K1 .EQ. 0 ) K1 = 4
         IAD = LOTA(K,NCOL)
         IF ( IAD .EQ. 0 ) GOTO 10
            L = LOTA(K,NTYE) * MMFR(K1)*LVECT
            DO 9 KK=1,L
               M(IAD+KK-1) = 0
    9       CONTINUE
   10 CONTINUE
C
C     REMNEWSSAGE DES TABLEAUX
C     ------------------------
      IF (NDIM .EQ. 3) THEN
         NOS = 1
      ELSE IF (NDIM .EQ. 2) THEN
         NOS = 2
      END IF
C     ---------------------------
C     -----   LES MATRICES  -----
C     ---------------------------
      INOTEL = 1
      INLOSM = 1
      IF ( IEMILI .NE. 0 ) THEN
         NPRO   = 1
         IAPRO  = NZMILI(2,2)
C
C        LES SOUS-DOMAINES (VOLUMES EN 3D SURFACES EN 2D)
C        -----------------------------------------------
         IADR  = NZMILI(2,2+NOS)
         IADR1 = NZMILI(2,6+NOS)
         NBGR  = M(NZMILI(2,2)+NOS-1)
         NBGR1 = M(NZMILI(2,2)+NOS+3)
         IAD1M = LOTA(NOS,NCOL)
         IAD1R = LOTA(NOS+4,NCOL)
         LM    = LOTA(NOS,NTYE)
         LR    = LOTA(NOS+4,NTYE)
         N1    = NOS+4
         NNART = 0
         I1    = 0
         NARL  = 0
         CALL REMNEW(M,M(IADR),M(IAD1M),M(IAD1R),LM,LR,NDSDE,NPRO,
     +              NOTEL((INOTEL-1)*LSUP+1),X, NDIM,NPO,I1,NARL,
     +              IAN,NBGR,NTYPE,LSUP,FORCE,MILIEU)
C
C        PAR ELEMENT
C
         IF ( NBGR1 .NE. 0 ) THEN
            I1   = 0
            CALL REMNE1(M,M(IADR1),NPEL,ETRE,NPRO,N1,
     +                  NOTEL((INOTEL-1)*LSUP+1),M(IAD1M),M(IAD1R),
     +                  LM,LR,M(IAPRO),X,NDIM,NPO,I1,IAN,NBGR1,
     +                  NAR,NNART,NTYPE,LSUP,FORCE,MILIEU)
         END IF
C
C        LES SURFACES ,ARETES,POINTS
C        ---------------------------
         DO 11 IC = NOS+1,4
            IADR  = NZMILI(2,2+IC)
            IADR1 = NZMILI(2,6+IC)
            NBGR  = M(NZMILI(2,2)+IC-1)
            NBGR1 = M(NZMILI(2,2)+IC+3)
            IAD1M = LOTA(IC,NCOL)
            IAD1R = LOTA(IC+4,NCOL)
            LM    = LOTA(IC,NTYE) 
            LR    = LOTA(IC+4,NTYE)
            N1    = IC+4   
            IF ( IC .EQ. 2) THEN
               IAD2   =  0
               NNART  = NBFACE(NCODE)
               IF (NNART .GT. 0) INOTEL = INOTEL + 1
            ELSE IF (IC .EQ. 3) THEN
               IAD2   = NBFACE(NCODE)*LSUP
               NNART  = NBARET(NCODE)
               INOTEL = INOTEL + MAX(NBFACE(NCODE),1)
            ELSE IF (IC .EQ. 4) THEN
               IAD2   = (NBFACE(NCODE) + NBARET(NCODE))*LSUP
               NNART  = NBSOME(NCODE)
               INOTEL = INOTEL + NBARET(NCODE)
            END IF
            I1     = 0
            CALL REMNE2(M,M(IADR),M(IAD1M),M(IAD1R),LM,LR,NDSDE,NPRO,
     +                  NOTEL((INOTEL-1)*LSUP+1),X,NDIM,NPO,I1,
     +                  IAN,NBGR,NAR(IAD2+1),NNART,NTYPE,LSUP,
     +                  FORCE,MILIEU)
C
C           PAR ELEMENT
C
            IF ( NBGR1 .NE. 0 ) THEN
               I1     = 0
               CALL REMNE1(M,M(IADR1),NPEL,ETRE,NPRO,N1,
     +                     NOTEL((INOTEL-1)*LSUP+1),M(IAD1M),M(IAD1R),
     +                     LM,LR,M(IAPRO),X,NDIM,NPO,I1,IAN,NBGR1,
     +                     NAR(IAD2+1),NNART,NTYPE,LSUP,
     +                     FORCE,MILIEU)
C
            END IF
 11      CONTINUE
         INOTEL = INOTEL + NBSOME(NCODE)
      END IF
C     -----------------------------------
C     -----   LES SECONDS MEMBRES   -----
C     -----------------------------------
      IF (IEFORC .NE. 0) THEN
         NPRO   = 2
         INLOSM = INOTEL
         IAPRO  = NZFORC(2,2)
C
C        LES SOUS-DOMAINES (VOLUMES EN 3D SURFACES EN 2D)
C        -----------------------------------------------
         IADR  = NZFORC(2,2+NOS)
         IADR1 = NZFORC(2,6+NOS)
         NBGR  = M(NZFORC(2,2)+NOS-1)
         NBGR1 = M(NZFORC(2,2)+NOS+3)
         IAD1  = LOTA(8+NOS,NCOL)
         L     = LOTA(8+NOS,NTYE)
         N1    = NOS+4
         NNART = 0
         I1    = 0
         NARL  = 0
         IF (L .NE. 0)
     +   CALL REMNEW(M,M(IADR),M(IAD1),M(IAD1),L,0,NDSDE,NPRO,
     +               NOTEL((INOTEL-1)*LSUP+1),X,
     +               NDIM,NPO,I1,NARL,IAN,NBGR,NTYPE,LSUP,
     +               FORCE,MILIEU)
C
C        PAR ELEMENT
C
         IF ( NBGR1 .NE. 0 ) THEN
            I1   = 0
            CALL REMNE1(M,M(IADR1),NPEL,ETRE,NPRO,N1,
     +                  NOTEL((INOTEL-1)*LSUP+1),M(IAD1),M(IAD1),L,0,
     +                  M(IAPRO),X,NDIM,NPO,I1,IAN,NBGR1,NAR,
     +                  NNART,NTYPE,LSUP,FORCE,MILIEU)
         END IF
C
C        LES SURFACES ,ARETES,POINTS
C        ---------------------------
         DO 12 IC = NOS+1,4
            IADR  = NZFORC(2,2+IC)
            IADR1 = NZFORC(2,6+IC)
            NBGR  = M(NZFORC(2,2)+IC-1)
            NBGR1 = M(NZFORC(2,2)+IC+3)
            IAD1  = LOTA(8+IC,NCOL)
            L     = LOTA(8+IC,NTYE)
            N1    = IC+4
            IF ( IC .EQ. 2) THEN
               IAD2   =  0
               NNART  = NBFACE(NCODE)
               IF (NNART .GT. 0)  INOTEL = INOTEL + 1
            ELSE IF (IC .EQ. 3) THEN
               IAD2   = NBFACE(NCODE)*LSUP
               NNART  = NBARET(NCODE)
               INOTEL = INOTEL + MAX(NBFACE(NCODE),1)
            ELSE IF (IC .EQ. 4) THEN
               IAD2   = (NBFACE(NCODE) + NBARET(NCODE))*LSUP
               NNART  = NBSOME(NCODE)
               INOTEL = INOTEL + NBARET(NCODE)
            END IF
            I1     = 0
            CALL REMNE2(M,M(IADR),M(IAD1),M(IAD1),L,0,NDSDE,NPRO,
     +                  NOTEL((INOTEL-1)*LSUP+1),X, NDIM,NPO,I1,
     +                  IAN,NBGR,NAR(IAD2+1),NNART,NTYPE,LSUP,
     +                  FORCE,MILIEU)
C
C           PAR ELEMENT
C
            IF ( NBGR1 .NE. 0 ) THEN
               I1     = 0
               CALL REMNE1(M,M(IADR1),NPEL,ETRE,NPRO,N1,
     +                     NOTEL((INOTEL-1)*LSUP+1),
     +                     M(IAD1),M(IAD1),L,0,M(IAPRO),X,NDIM,NPO,
     +                     I1,IAN,NBGR1,NAR(IAD2+1),NNART,NTYPE,LSUP,
     +                     FORCE,MILIEU)
            END IF
C
 12      CONTINUE
      END IF
      END

