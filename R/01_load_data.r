load_data <-function(path) {
    if(!file.exists(path)){
        stop("file doesnt exist")
    }

    df <-read.csv(path,stringsAsFactors=FALSE)

    if(ncol(df)==0){
        stop("dataset is empty")
    }
    
    message("Data Loaded")

    return(df)

}