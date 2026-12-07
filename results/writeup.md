I would recommend using the demand-based placement over the even placement. 
There were more served requests (~862 compared to ~828) and fewer unserved requests (~111 compared to ~145) in the demand placement compared to the even placement, respectively. 
Our objective is to minimize the amount of unserved customers. 
The mean difference is 34.00667, and the confidence interval is (31.436, 36.577). Our t-test yielded a test statistic of t=26.144 and a p-value of < 2.2e-16, indicating that there is a statistically significant difference in the number of completed bike requests between the two demand placement groups. 
When we tried the small placement simulation with 10 bikes and dummy data, the demand based placement also makes more sense (allocating 7 bikes to one station and 3 bikes to another station instead of 5 bikes equally). 

Summing the mean served and mean unserved requests yields over 973 for both even and demand-based placements. 

<img width="596" height="376" alt="image" src="https://github.com/user-attachments/assets/30a8b1a5-7760-472d-b91e-3ff8dcf0d045" />


| Placement Type | Mean Served Requests | Mean Unserved Requests |
| --- | --- | --- |
| even | 828.4667 | 145.4467 |
| demand | 862.4733	| 111.4400 |
