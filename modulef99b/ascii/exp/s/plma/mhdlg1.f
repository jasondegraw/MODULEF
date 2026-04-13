      SUBROUTINE MHDLG1(HX,HY)
C ----------------------------------------------------------------------
C
C     SOUS-PROGRAMME MHDLG1
C
C ----------------------------------------------------------------------
C
C     BUT:
C     ---
C     TRANSMISSION DE LA LEGENDE A SUBROUTINE TRIANG
C
C ----------------------------------------------------------------------
C     PROGRAMMEUR: MICHEL SERMANGE,INRIA,JANVIER 82
C ----------------------------------------------------------------------
C
      COMMON /MHDL1/NS,NT
      TNS=NS
      TNT=NT
      CALL POSA(XA,YA)
      ESP=3.*HY
      CALL PCARA(0.,0.,2,'NOMBRE DE SOMMETS  =',20,HX,HY,1.,0.)
      CALL NOMBA(HX,0.,2,TNS,-1,HX,HY,1.,0.)
      YA=YA-ESP
      CALL TRAA(XA,YA,0)
      CALL PCARA(0.,0.,2,'NOMBRE DE TRIANGLES=',20,HX,HY,1.,0.)
      CALL NOMBA(HX,0.,2,TNT,-1,HX,HY,1.,0.)
      END
