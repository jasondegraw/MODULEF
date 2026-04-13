      real function valsol(i,j,solut,nbc,n)
      integer i,j,nbc,n
      real solut(nbc,n)

      valsol=solut(j,i)
      end
      
