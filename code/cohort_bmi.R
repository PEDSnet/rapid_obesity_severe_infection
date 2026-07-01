get_95_perc_val <- function(){

    # Get LMS for this age/sex ---
    ref <- childsds::cdc.ref  # CDC 2000 growth reference

    all_ref = data.frame()
    for (age in seq(2, 20, by = 0.1)){
        for (gender in c("female", "male")){
            all_ref <- rbind.data.frame(childsds::make_percentile_tab(
                                ref,
                                item = "bmi",
                                age  = age,       # 10 years
                                sex  = gender,
                                perc = 95), all_ref)
        }
    }

    return(all_ref)
}
