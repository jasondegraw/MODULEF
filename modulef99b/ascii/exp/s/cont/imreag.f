      SUBROUTINE IMREAG (A,MAXA,LIMLIG,LIMCOL,UXY,SMXY,
     .                   BDC3,NNCV,TRIGOG)
C
C***********************************************************************
C     BUT : IMPRESSION DES REACTIONS SUR LES NOEUDS BLOQUES, COMPTE
C           TENU, EVENTUELLEMENT, DES CONDITIONS MIXTES BLOCAGES ET
C           ROTATIONS EN REPERES LOCAUX (N,T).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*5      TEXTE,TEXT0(2)
      LOGICAL          MIXBLR,PROF
      INTEGER          BDC3(3,*),EQUA,MAXA(NTDL+1),LIMLIG(*),
     .                 LIMCOL(*),NNCV(2,*)
      DOUBLE PRECISION A(*),ANGLE,RESIDU,SMXY(NTDL),UXY(NTDL),
     .                 TRIGOG(4,*)
      COMMON /CTFPAR/  NTDL,CTFPA1(2),NB,CTFPA2(3),NBNC,CTFPA3(7)
      COMMON /CTFLOG/  PROF,CTFLO1(5),MIXBLR,CTFLO2(8)
      DATA             TEXT0 /'1-ER ','2-EME'/
C
      IW = IINFO ('I')
      WRITE (IW,'(///8X,72(1H+)/8X, ''* REACTIONS SUR LES NOEUDS BLOQUES
     .''/)')
C
      DO 2 I=1,NB
      ND    = BDC3(2,I)
      EQUA  = 2*(ND-1)+BDC3(3,I)
      TEXTE = TEXT0(BDC3(3,I))
      IF (MIXBLR)  THEN
         DO 1 J=1,NBNC
         IF (NNCV(1,J).EQ.ND)  THEN
            ANGLE=DABS (TRIGOG(1,IABS (NNCV(2,J))))
            IF (ANGLE-180.D0 .GT. 1.D-10) THEN
               WRITE (IW,'(10X,''NOEUD NO :'',I5,''  C.-L. EXPRIMEES EN 
     .- REPERE (N,T) NON TRADUCTIBLES'')')  ND
               GO TO 2
            END IF
         END IF
    1    CONTINUE
      END IF
      IF (PROF)  THEN
         CALL RESEQP (EQUA,A,MAXA,LIMLIG,LIMCOL,UXY,SMXY,RESIDU)
      ELSE
         CALL RESEQM (EQUA,A,MAXA,LIMLIG,UXY,SMXY,RESIDU)
      END IF
      WRITE (IW,'(10X,''NOEUD NO :'',I5,''  REACTION SUR SON '',A5,'' D.
     .-L. :'',G16.6)')  ND,TEXTE,REAL (RESIDU)
    2 CONTINUE
C
      END
