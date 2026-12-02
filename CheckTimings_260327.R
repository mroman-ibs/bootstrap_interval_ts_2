# function to check timings

CheckTimings <- function(inputSample,iterations=100,blockLength=5,geomProb = 1/(blockLength+1),times=100,...)
{
  set.seed(123456)
  
  output<- microbenchmark(nbb=SimulateBootstrap(inputSample=inputSample,iterations=iterations,bootstrapType="SampleNBB",
                                                   blockLength=blockLength,
                                                   ...),
                          
                          mbb=SimulateBootstrap(inputSample=inputSample,iterations=iterations,bootstrapType="SampleMBB",
                                                   blockLength=blockLength,
                                                   ...),
                          
                          stb=SimulateBootstrap(inputSample=inputSample,iterations=iterations,bootstrapType="SampleStatBoots",
                                                   geomProb=geomProb,...),
                          
                          imeb=SimulateBootstrap(inputSample=inputSample,iterations=iterations,bootstrapType="SampleMEBoot",
                                                   ...),
                          times=times)
  
  return(output)
  
}
