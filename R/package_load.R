# Copyright © 2023 Mount Hood Environmental
# This R script is protected under copyright law. All rights reserved. No part of this script may be reproduced,
# distributed, or transmitted in any form or by any means, including photocopying, recording, or other electronic
# or mechanical methods, without the prior written permission of the copyright owner, except in the case of brief 
# quotations embodied in critical reviews and certain other noncommercial uses permitted by copyright law.
# For permissions requests or inquiries, please contact:
# Mark Roes 
# mark.roes@mthoodenvironmental.com

#' @title Loads or installs packages from CRAN
#'
#' @description 
#'
#' @author Mark Roes
#'
#' @param package_list list of required packages
#' 


package_load = function(package_list = c()){
  
  options(repos = structure(c(cran="https://ftp.osuosl.org/pub/cran/")))  
  
  if (length(setdiff(package_list, rownames(installed.packages()))) > 0) {
    install.packages(setdiff(package_list, rownames(installed.packages())))  
  }  
  lapply(package_list, require, character.only=TRUE)
  
}