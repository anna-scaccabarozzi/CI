
# This file is a generated template, your changes will not be overwritten

mpiClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mpiClass",
    inherit = mpiBase,
    private = list(
        .run = function() {
          
          if  (length(self$options$indicators) == 0 ||
               is.null(self$options$stat_unit) ||
               is.null(self$options$polarity))
            return()
 
          ###### PARAMS ########################################################
          
          # polarity vec: in two steps:
          polarity_vec = unlist(strsplit(self$options$polarity, ","))
          polarity_vec = gsub('\\s', "", polarity_vec)  # here strip spaces
          
          ######################################################################
          
          if (nrow(self$data)==0) {
            jmvcore::reject("Data frame is empty.",
                            code='')
          }
          
          
          if (length(self$options$indicators) < 2) {
            jmvcore::reject("At least two indicators should be selected ({} indicator/s selected)",
                            code='',
                            length(self$options$indicators))
          }
          
          if (all(polarity_vec == 'POS' | polarity_vec == 'NEG') == FALSE) {
            jmvcore::reject("Polarity can only be POS (positive) or NEG (negative). Please provide a comma 
                            separated string of POS or NEG values, one for each indicator.",
                            code=''
                            )
          }
          
          
          
          if (length(polarity_vec) != length(self$options$indicators)) {
            jmvcore::reject("Polarity must list one value per indicator ({} indicator/s selected, {}
                            values given).", 
                            code = '', 
                            length(self$options$indicators),
                            length(polarity_vec))
          }
          
          ## Add a Notice element for the non-fatal case (missing values)
          
          rows_with_na = sum(apply(is.na(self$data), 1, any))  

          
          if (rows_with_na > 0) {
            notice <- jmvcore::Notice$new(
              options=self$options,
              name='violationNotice',
              type=jmvcore::NoticeType$STRONG_WARNING
            )
            notice$setContent(paste0(rows_with_na, " rows contained `NA`: the
                                               scores may be misleading."))
            self$results$insert(1, notice)
          }
          
          
          
          ######################################################################
          
          
          ##### 1) Getting started
          self$results$getting_started$setContent("<h2>Getting started</h2>
                                                    <div>
                                                    This module allows you to compute the <b>Mazziotta Pareto index (MPI)</b><br>
                                                    To get started, you can use the example dataset 'data_wide_mpi_mean_maps.omv', available in the 'data/' directory of this module. 
                                                    This example dataset is the BLI_2017 dataset from the Compind library.<br>
                                                    Your input data should be in wide format. They should contain the columns of the individual indicators
                                                    that you want to combine, <b>Indicators names</b>, and the column that identifies your statistical units, <b>Statistical unit</b>.<br>
                                                    If your data are in long format, I advise you to load the module jReshape from the jamovi library and to use it to reshape
                                                    your dataset.<br>
                                                    No missing data should be included in your dataset.<br>
                                                    <br>  
                                                    To compute the MPI, you should input the <b>Polarity</b> of each indicator, which can be either positive (POS) or negative (NEG). For instance, 
                                                    for two indicators with positive polarity you should input: POS, POS.<br>
                                                    Then you select the <b>Penalty</b> of your composite indicator: Positive or Negative.<br>
                                                    Finally, you can specifiy the <b>Saving path</b> where the output dataset will be saved. The path should end with the filename you choose
                                                    for the final dataset, and it should end with the .csv extension.<br>
                                                  </div")
          
    
          
          ###### 2) Compute mpi scores #########################################
          
          #self$results$check$setContent(f_test_20261223(4)) 
  
          # normalize data with standardization
          data_norm = normalise_ci(self$data,
                                   which(names(self$data)%in%self$options$indicators), #which(names(self$data)%in%names(self$data)[sapply(self$data, is.numeric)]),  #individual_indicators_indexes, the numeric columns of self$data
                                   polarity_vec,
                                   method=1,z.mean=100, z.std=10) 
          # compute scores
          results <- ci_mpi_MODIFIED1(x=data_norm$ci_norm,
                                      indic_col =  match(self$options$indicators, colnames(data_norm$ci_norm)),
                                      penalty= self$options$penalty
          )

          
          mydata <- self$data %>%
            mutate(mpi_score = results$ci_mpi_est,
                   mpi_rank = rank(-results$ci_mpi_est, na.last=T, ties.method = "average"))

          
          ##### 4) TABLE ####
          
          
          # Select the colnames of the columns in the table
          cols_to_add_table = append(c(self$options$stat_unit ),c('mpi_score', "mpi_rank"))
          
          
          # Initialize the table
          table <- self$results$CI_table
          
          for (i in seq_along(cols_to_add_table)) {
            table$addColumn(cols_to_add_table[i])
          }
          
          
          # Set row content for each row:
          
          for (i in seq_len(nrow(mydata))) {
            named_list = list()
            for (j in cols_to_add_table) {  #names(mydata)
              named_list[['ID']] = i
              named_list[[j]] =  mydata[i,j] 
              if (j == self$options$stat_unit ) {
                named_list[[j]] = stringr::str_sub(mydata[i,j], 1, 21)}
            }
            table$addRow(rowKey=i, values=named_list)
          }
          
          ##### SAVE CSV  ######################################################
          #utils::write.csv(mydata,
          #                 self$options$saving_path,  # note: no need to convert slash
          #                 row.names = FALSE)
          
          ##### 6) open action:  ################################################
          
          if (self$options$open) {
            # 1. Retrieve the option object
            option <- self$options$option('open')
            
            # 2. Check for compatibility
            if (is.null(option$perform))
              return()
            
            # 3. Call $perform() with a callback
            option$perform(function(action) {
              # Perform logic (e.g., create a data frame)
              list(
                data = mydata,
                title = 'Results from Action'
              )
            })
          }
          
        }
    )
)

