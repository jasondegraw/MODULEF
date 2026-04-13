      subroutine gen_sections(i)
      integer i
c     a partir d'une topo et d'une solution
c     gener une topo de la coupe et la solution associees a cette coupe
c     si i=0 la section est generee dans une dimension inferieure
c     si i=1 la section est generee dans la meme dimension
       include 'td2d.ins'
       include 'bds.ins'
c ====================================================================== 
      integer sav,sav1
      real bbeta

      affichage=generation
      g_sect=i
      call clip(.false.)
      call fentr2(f(1,fmark),f(2,fmark),f(3,fmark),f(4,fmark))
      if(dimfen(fmark).eq.3)then        
        bbeta=atan((f(4,fmark)-f(3,fmark))/(f(2,fmark)-f(1,fmark))
     +                 *tan(alpha(fmark)))
        text(1:3)='NNN'
        sav=qvoir(fmark)
        sav1=modcut(fmark)
        qvoir(fmark)=pas_peau    ! pas de peau pour avoir que la section 
        modcut(fmark)=section_cut   ! pour n'avoir que la section 
        call aff_3d(fmark,bbeta)   ! simulation en 3D 
        qvoir(fmark)=sav
        modcut(fmark)=sav1
      elseif(dimfen(fmark).eq.2)then    
        call aff_2d(fmark,bbeta)   ! simulation en 2D 
      endif
      affichage=oui ! affichage normal maintenant 
      end
