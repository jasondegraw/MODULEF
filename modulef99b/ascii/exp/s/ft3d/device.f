      SUBROUTINE DEVICE(II,IPARAM,CPARAM)
      INTEGER IPARAM(*) ,II
      CHARACTER *(*)CPARAM
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT :   INITIALISATION POUR LE PERIF  II
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

      include 'data_f3d.ins'

      INTEGER I,NBDEV(2)
      INTEGER F3D(2)
      REAL BIDON(4)
      INTEGER IBID(2)
      REAL INF,RR,VV,BB
C--------------------------------------------------------------------
      DATA F3D(1)/0/,F3D(2)/0/
C
      IF(II.EQ.0)THEN
C       CAS PARTICULIER SI II=0  ON IMPRIME TOUS LES PERIPHERIQUES
C       DEMANDE DU NOMBRE DE PERIFS IMPLEMENTES 
        IDEVIC=0
        CALL PERFGN(0,BIDON,BIDON,BIDON,0,0,0,NBDEV,' ')
        DO 987 I=1,NBDEV(1)
          IDEVIC=I
          CALL PERFGN(-1,BIDON,BIDON,BIDON,IDEVIC,0,0,IPARAM,' ')
987     CONTINUE
        CALL WCHARI(0,' DANS CE CAS ON QUITTE LE JOB ')                 #FR
c       CALL WCHARI(0,' IN THAT CASE WE LEAVE THE JOB ')                #GB
        IPARAM(1)=NBDEV(1)
        RETURN
      ENDIF 

      IDEVIC=ABS(II)
      INF=1.E+16
      INDNAM=0
      MAXSTK=10
      MAXAS=10
      INDAS=0
      INDSTK=0
      DO 100 I=1,3
        PLAST(I)=0.
        P1(I)=0.
100   CONTINUE
      PLAST2(1)=0.
      PLAST2(2)=0.
      P1(4)=1.
      P2(4)=1.
      NOM6C(2)=F3D(1)
      NOM6C(3)=F3D(2)
      IF(II.LT.0)THEN
        CALL PERFGN(-3,BIDON,BIDON,BIDON,II,0,0,IPARAM,CPARAM)
      ENDIF
      WITHN3(1)=1.7
      WITHN3(2)=1.7
      WITHN3(3)=1.7
      WITHN3(4)=1.7
      WITHN3(5)=1./INF
      WITHN3(6)=INF
      FPERS=.FALSE.
      SHNT3=.FALSE.
      SHNT2=.FALSE.
      FSTERE=.FALSE.
      IDRAW=0
      EPAIS=0.1
      TAILTX=0.25
      SENSTX=0.
      ITENS=0
      ICLIG=0
      ICOUL=1
      CALL PERFGN(1,BIDON,BIDON,BIDON,IDEVIC,0,0,IPARAM,CPARAM)
      CALL PERFGN(17,SCREEN,SCREEN,BIDON,0,0,0,IBID,' ')
      CALL PERFGN(17,ONTO,ONTO,BIDON,0,0,0,IBID,' ')
      CALL PERFGN(17,MASQ,MASQ,BIDON,0,0,0,IBID,' ')
      CALL PERFGN(17,WITHN,WITHN,BIDON,0,0,0,IBID,' ')
      CALL MATUNI(MATSCE)
      CALL CLIP(.TRUE.)
      CALL CLIP3(.TRUE.,.TRUE.)
C     EPAISSEUR MINCE
      CALL THICK(0.1)
C     TRACE DES TEXTES
      CALL DRW3TX(0.35,0.,0)
C     TRACE DES TRAITS
      CALL DRAW3(0)
      CALL INBCOL(I)
      IF(I.EQ.2)THEN
        CALL LIGH3(-1,-1,1)
      ELSE
C       COULEUR DU FOND ?
        CALL LIGH3(-1,-1,0)
        CALL INQCOL(RR,VV,BB)
C       INVERSE DE LA COULEUR DU FOND 
        CALL SETCOL(1.-RR,1.-VV,1.-BB)
      ENDIF
      END
