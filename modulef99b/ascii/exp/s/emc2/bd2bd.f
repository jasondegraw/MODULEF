      subroutine bd2bd
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c     elle convertie la bd de appli2 en bd standart
c
      integer i
c      integer j,k,ref
 
      if(typebd.eq.const)then
        call scrtch('bd2bd:on est deja dans le type const de bd')
        return
      endif
c      print*,'bd2bd:ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      print*,'bd2bd: On converti la bd de appli2 '
     +      ,'en bd standart. On perd tous les domaines'
c     init pour les listes
      comp=nil
      sdomn=nil
      link=nil
 
      do 1 i=1,ptbd
        if(bd(0,i).eq.arc.or.bd(0,i).eq.segmen.or.bd(0,i).eq.spline)
     +  then
c         suppression des points extremite
          if(adp1(i).ne.nul)then
            bd(0,adp1(i))=vide
          endif
          if(adp2(i).ne.nul)then
            bd(0,adp2(i))=vide
          endif
        elseif(bd(0,i).eq.point)then
          nuref1(gauche,i)=0
          nuref2(gauche,i)=0
          nuref1(droit,i)=0
          nuref2(droit,i)=0
        endif
        adp1(i)=nul
        adp2(i)=nul
1     continue
      do 2 i=ptbd+1,finbd
        if(bd(0,i).eq.arc.or.bd(0,i).eq.segmen.or.bd(0,i).eq.spline)
     +  then
        call scrtch('BIZARRE on trouve des elements au dessus de ptbd')
        print*,'BIZARRE on trouve des elements au dessus de ptbd',i
        print*,'bd2bd:ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
        endif
2     continue
      typebd=const
c      print*,'bd2bd:ptbd=',ptbd,' finbd=',finbd,' finbd3=',finbd3
      return
      end
