### Mapping of all models used in this project
Their performance, how they could improve and how the whole compares to the content seen in class

#MODEL 1 - RANDOM FOREST
The random forest went through multiple iterations, with preprocessing and fine tuning. 
This is the baseline model, the 80/20 split and the seed remain the same across all 
codes to as to guarantee a fair comparison. 

METRICS - R2: 0.596 , RMSE: 16.5

#MODEL 2 -  NEURAL NETWORK
A very basic sequential neural network that uses the exact same setup as the RF. 

REGULAR METRICS - R2: 0.4766
TUNED METRICS -  R2: 0.533

#MODEL 3 - RANDOM FOREST WITH LIGHTBGM
Basic light GBM run to tune a new forest, keeping the setup of the original one. Set 25 times
R2: 0.661

#MODEL 4 - RANDOM FOREST WITH XGBOOST
Using XGBOOST on a random forest, is has the advantage of keeping missing values, 
which could potentially explain why its performance is better (could use a confusion matrix)

METRICS - R2: 0.671, RMSE: 14.5

## WHAT TO ADD

Stacking ? - tried, it seems to be overfitting like crazy
Run the data on the XGBoosted RF with new datasets?
Look at rebalancing?
