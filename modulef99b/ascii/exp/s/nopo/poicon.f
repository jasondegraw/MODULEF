      SUBROUTINE POICON(M,NOP21,NOP22,COOR1,COOR2,EPS,NBPOC,NTPOC1,
     +                    NTPOC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TROUVER LES POINTS COMMUNS A 2 MAILLAGES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.GEORGE 1986
C  ...................................................................
      DIMENSION NOP21(*),NOP22(*),COOR1(*),COOR2(*),NTPOC(*),M(*),
     +          NTPOC1(*)
  100 FORMAT(/' NOMBRE DE SOMMETS CONFONDUS GEOMETRIQUEMENT : ',I6/)
  110 FORMAT(/' ** LEUR LISTE ( SP. POICON ) : ')
  120 FORMAT(4(' |',I6,'   , ',I6))
  130 FORMAT(/)
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
      NDIM   = IEGAL('DIMENSION ESPACE',NOP21(1),NOP22(1))
      NTACOO = IEGAL('TYPE DES AXES DE COOR.',NOP21(27),NOP22(27))
      NP1 = NOP21(22)
      NP2 = NOP22(22)
      NBHCD = MAX(256,NP1)
      CALL READRE(1,':HCD',IAHCD,NBHCD,M,NRET)
      CALL RCPNTS(NDIM,COOR1,NP1,COOR2,NP2,NTPOC1,NTPOC,EPS,M(IAHCD),
     +            NBHCD,NBPOC)
      CALL TUER(':HCD',M)
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,100) NBPOC
      IF ( NBPOC .EQ. 0 ) RETURN
      IF ( IMPRE .LT. 3 ) RETURN
         CALL READRE(1,':IMP',IAIMP,2*NBPOC,M,NRET)
         LONG = 0
         DO 1 J=1,NP2
            I1 = NTPOC(J)
            IF ( I1 .NE. 0 ) THEN
               LONG = LONG + 1
               M(IAIMP+2*(LONG-1)  ) = I1
               M(IAIMP+2*(LONG-1)+1) = J
            END IF
    1    CONTINUE
         WRITE (IMPRIM,110)
         WRITE (IMPRIM,120) (M(IAIMP+2*(J-1)),M(IAIMP+2*(J-1)+1),
     +                      J=1,LONG)
         WRITE (IMPRIM,130)
         CALL TUER(':IMP',M)
      END
