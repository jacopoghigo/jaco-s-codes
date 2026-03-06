


if "`c(username)'"== "USER1" {
	
	cd "$workdir"
	
}

if "`c(username)'"== "USER2" {
	
	cd "$workdir"
	
}



use final_data/cpsidv/rates_SA.dta, clear

matrix transition = J(_N,1,1)  // A single column matrix, with only 1.
foreach today in e u n {
  foreach tomorrow in e u n {
  	forval origin = 0/11 {
		forval destination = 0/11 {
			mkmat flow_`today'`tomorrow'_`origin'_`destination', matrix(tmp) //Transform the variables into column matrixes.
			matrix transition = transition, tmp // And append them.
		}
	}
  }
}

mata
  mata clear
  allTransitions = st_matrix("transition")
  ctTransitions = J(rows(allTransitions),1296,-1) // Creates a _N x 9 matrix. Each column is a flow variable.
  allLambdas = J(rows(allTransitions),1296,-1) // Creates a -1 matrix of the same dimension. This will store the generator matrix.
  transition = J(36,36,0) // Temorary matrix.
  for (date=1;date<=rows(allTransitions);date++) {
    ind=2
    for (jj=1;jj<=36;jj++) {
      for (nn=1;nn<=36;nn++) {
        transition[jj,nn] = allTransitions[date,ind]
        ind = ind +1
      }
    } // For each date, it transforms a row of the ctTransition Matrix into a 3x3 matrix, each row is a origin sector, each column a destination sector. 
  
    evecs = .
    evals = .
    eigensystem(transition,evecs,evals) // Compute eigenvalues and eigenvectors.
    lnEvals = ln(evals)
    lambda = evecs * diag(lnEvals) * luinv(evecs) // Creates generator matrix for time t: instantaneous transition rates.
  
    ctTrans = J(36,36,1)-exp(-lambda) // different from EHS! Creates continuous-time transition matrix. This versione estmates the cumulative probability of leaving the current state. If you move along the diagonal: probability of staying. Off-diagonal: mass of exit probability distirbuted across destination sectors. 
    for (jj=1;jj<=36;jj++) {
      ctTrans[jj,jj] = 1-rowsum(ctTrans[jj,1...])+ctTrans[jj,jj]
    } // Checks that rows sum up to one and correct if not.
    ctTrans = Re(ctTrans) // Takes only the real part.
    lambda = Re(lambda)
    ctTransitions[date,.] = rowshape(ctTrans,1) // Fills the row of the original _Nx9 matrix with the "flattened version" of the 3x3 temporary matrix.
    allLambdas[date,.] = rowshape(lambda,1)
  }
  
  st_matrix("ctTransitions",ctTransitions)
  st_matrix("allLambdas",allLambdas)

end

svmat double ctTransitions, name(ctflow_)
svmat double allLambdas, name(ctlambda)







**Step1- Rename ctflow
local col = 1
foreach flow in ee eu en ue uu un ne nu nn {
    forval origin = 0/11 {
        forval destination = 0/11 {
            capture confirm variable ctflow_`col'
            if !_rc {
                rename ctflow_`col' ctflow_`flow'_`origin'_`destination'
                replace ctflow_`flow'_`origin'_`destination' = 0 if ctflow_`flow'_`origin'_`destination' < 0
            }
            local col = `col' + 1
        }
    }
}


* Step2: Rebuild diagonals to ensure rows sum to 1


foreach flow in ee uu nn {
    forval origin = 0/11 {
        replace ctflow_`flow'_`origin'_`origin' = 1
        forval destination = 0/11 {
            if `destination' != `origin' {
                replace ctflow_`flow'_`origin'_`origin' = ///
                    ctflow_`flow'_`origin'_`origin' - ctflow_`flow'_`origin'_`destination'
            }
        }
    }
}

* Step 3: (Optional) Drop or clean ctlambda variables if present
ds ctlambda*, has(type numeric)
foreach v in `r(varlist)' {
    drop `v'
}

* Step 4: Order variables for consistency
local myorder ""
foreach flow1 in e u n {
    foreach flow2 in e u n {
        forval origin = 0/11 {
            forval destination = 0/11 {
                local varname = ctflow_`flow1'`flow2'_`origin'_`destination'
                capture confirm variable `varname'
                if !_rc {
                    local myorder "`myorder' `varname'"
                }
            }
        }
    }
}

order year month  `myorder'


drop flow_*


save final_data/cpsidv/rates_SA_CT.dta, replace


*********THREE SECTORS CLASSIFICATION**********


use final_data/cpsidv/rates_SA_three.dta, clear



matrix transition = J(_N,1,1)  // A single column matrix, with only 1.
foreach today in e u n {
	forval origin = 0/3 {
		foreach tomorrow in e u n {
			forval destination = 0/3 {
				mkmat flow_`today'`tomorrow'_`origin'_`destination', matrix(tmp) //Transform the variables into column matrixes.
			matrix transition = transition, tmp // And append them.
			}
		}
	}
}




mata
  mata clear
  allTransitions = st_matrix("transition")
  ctTransitions = J(rows(allTransitions),144,-1) // Creates a _N x 9 matrix. Each column is a flow variable.
  allLambdas = J(rows(allTransitions),144,-1) // Creates a -1 matrix of the same dimension. This will store the generator matrix.
  transition = J(12,12,0) // Temorary matrix.
  for (date=1;date<=rows(allTransitions);date++) {
    ind=2
    for (jj=1;jj<=12;jj++) {
      for (nn=1;nn<=12;nn++) {
        transition[jj,nn] = allTransitions[date,ind]
        ind = ind +1
      }
    } // For each date, it transforms a row of the ctTransition Matrix into a 3x3 matrix, each row is a origin sector, each column a destination sector. 
  
    evecs = .
    evals = .
    eigensystem(transition,evecs,evals) // Compute eigenvalues and eigenvectors.
    lnEvals = ln(evals)
    lambda = evecs * diag(lnEvals) * luinv(evecs) // Creates generator matrix for time t: instantaneous transition rates.
    ctTrans = J(12,12,1)-exp(-lambda) // different from EHS! Creates continuous-time transition matrix. This versione estmates the cumulative probability of leaving the current state. If you move along the diagonal: probability of staying. Off-diagonal: mass of exit probability distirbuted across destination sectors.
	ctTrans = Re(ctTrans) // Takes only the real part.
    for (jj=1;jj<=12;jj++) {
      ctTrans[jj,jj] = 1-rowsum(ctTrans[jj,1...])+ctTrans[jj,jj]
    } // Checks that rows sum up to one and correct if not.
    lambda = Re(lambda)
    ctTransitions[date,.] = rowshape(ctTrans,1) // Fills the row of the original _Nx9 matrix with the "flattened version" of the 3x3 temporary matrix.
    allLambdas[date,.] = rowshape(lambda,1)
  }
  
  st_matrix("ctTransitions",ctTransitions)
  st_matrix("allLambdas",allLambdas)

end

svmat double ctTransitions, name(ctflow_)
svmat double allLambdas, name(ctlambda)







**Step1- Rename ctflow

local col = 1
foreach flow1 in e u n {
	forval ind1 = 0/3 {
		foreach flow2 in e u n {
			forval ind2 = 0/3 {
				capture confirm variable ctflow_`col'
				if !_rc {
					rename ctflow_`col' ctflow_`flow1'`flow2'_`ind1'_`ind2'
					replace ctflow_`flow1'`flow2'_`ind1'_`ind2' = 0 if ctflow_`flow1'`flow2'_`ind1'_`ind2' < 0
				}
				local col = `col' + 1
			}
		}
	}
}


* Step2: Rebuild diagonals to ensure rows sum to 1


foreach flow in e u n {
	forval ind = 0/3 {
		drop ctflow_`flow'`flow'_`ind'_`ind'
	}
}



foreach flow in e u n {
	forval ind = 0/3 {
		egen rowsum = rowtotal(ctflow_`flow'*_`ind'_*)
		gen ctflow_`flow'`flow'_`ind'_`ind' = 1 - rowsum
		drop rowsum
	}
}

*********CHECK THAT ROWS SUM TO 1************
local i = 1


foreach stat in e u n {
    forval s = 0/3 {
        local vars

        foreach nextstat in e u n {
            forval d = 0/3 {
                local vars `vars' ctflow_`stat'`nextstat'_`s'_`d'
            }
        }

        egen check`i' = rowtotal(`vars')
        local i = `i' + 1
    }
}

summ check*
drop check*


* Step 3: (Optional) Drop or clean ctlambda variables if present
ds ctlambda*, has(type numeric)
foreach v in `r(varlist)' {
    drop `v'
}

* Step 4: Order variables for consistency
local ordering = ""
foreach flow1 in e u n {
	forval ind1 = 0/3 {
		foreach flow2 in e u n {
			forval ind2 = 0/3 {
				local ordering "`ordering' ctflow_`flow1'`flow2'_`ind1'_`ind2'"
			}
		}
	}
}

order year month `ordering'



save final_data/cpsidv/rates_SA_CT_three.dta, replace
