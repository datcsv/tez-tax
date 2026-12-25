################################################################################
#                                                                              #
# Copyright 2026 datcsv                                                        #
#                                                                              #
# Licensed under the Apache License, Version 2.0 (the "License");              #
# you may not use this file except in compliance with the License.             #
# You may obtain a copy of the License at                                      #
#                                                                              #
#   http://www.apache.org/licenses/LICENSE-2.0                                 #
#                                                                              #  
# Unless required by applicable law or agreed to in writing, software          #
# distributed under the License is distributed on an "AS IS" BASIS,            #
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.     #
# See the License for the specific language governing permissions and          #
# limitations under the License.                                               #
#                                                                              #
################################################################################

# Function to check nested lists for variables
list_check <- function(x, check) {
  y <- NA
  if (is.list(x) && length(x) > 0) {
    for (i in seq_along(x)) {
      if (!is.null(names(x)) && names(x)[i] %in% check) {
        if (length(x[[i]]) > 0) y <- x[[i]][[1]]
      }
      else {
        y <- list_check(x[[i]], check)
      }
      if (length(y) > 0 && !all(is.na(y))) break
    }
  }
  return(y)
}
