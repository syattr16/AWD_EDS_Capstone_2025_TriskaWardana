# Low-Cost Monitoring of Alternate Wetting and Drying (AWD) Implementation for Carbon Credit Projects

**Author:** Triska Wardana  
---

## Project Overview
This project evaluates a low-cost approach to monitoring Alternate Wetting and Drying (AWD) practices in smallholder rice systems using field water-level observations from approximately 130 pipes in a pilot project in the Philippines.

Due to substantial data gaps (~30% missing observations), a hybrid temporal–spatial imputation framework was developed to reconstruct water-level time series. The reconstructed dataset is then used to detect irrigation events, classify drying conditions, and quantify AWD implementation at the field level.

The results reveal a gap between AWD’s theoretical mitigation potential and its actual implementation, with many fields remaining continuously flooded.

---

## Research Question
How can AWD implementation in smallholder rice systems be reliably monitored using low-cost water-level data despite significant missing observations?

---

## Data
- Daily water-level measurements (cm) from field-installed observation pipes  
- ~130 monitoring pipes  
- Monitoring period: ~70 Days After Sowing (DAS)  
- Location: Philippines (pilot project)  
- ~30% missing observations  

---

## Methodology

### 1. Data Preparation
- Cleaned and reshaped raw data from wide to long format (pipe × day)
- Standardized values and ensured temporal ordering

### 2. Missing Data Diagnostics
- Quantified missingness overall, by pipe, and by DAS  
- Assessed relationship between missing values and prior observations  
- Missing data assumed approximately Missing At Random (MAR)

### 3. Hybrid Imputation
Missing values were reconstructed using:
- **Temporal interpolation:** within each pipe  
- **Spatial interpolation:** group-level (municipality-based) averages  
- **Fallback:** overall mean by DAS  

### 4. Irrigation Event Detection
- Defined as the **first daily increase ≥ 5 cm** within a jump sequence  
- Avoids double-counting multi-day increases  

### 5. Pre-Irrigation Dryness Classification
Based on the minimum water level over the previous three days:
- **Extreme dry:** ≤ -15 cm  
- **Somewhat dry:** > -15 cm and ≤ -5 cm  
- **Wet:** > -5 cm  

### 6. AWD Quantification
- AWD events = irrigation following **somewhat dry** or **extreme dry** conditions  
- AWD frequency calculated per pipe  

### 7. Flooding Persistence
- Continuous flooding assessed using maximum consecutive wet days  
- Wet day defined as water level > 0 cm  

### 8. Final Classification
Pipes classified as:
- Continuous flooded  
- Moderate AWD (1–2 cycles)  
- Extreme AWD (≥3 cycles)  
- No AWD detected  

---

## Key Findings
- ~30% missing data presents a significant MRV challenge  
- Rainfall and soil texture show weak correlation with water levels  
- Hybrid imputation improves data completeness and usability  
- Many fields remain continuously flooded, indicating limited AWD adoption  
- AWD implementation varies substantially across fields  

---

## Interpretation for MRV Applications
Low-cost monitoring can provide actionable insights into field-level water management, but data gaps and variability in farmer practices remain key constraints for robust carbon credit verification.

Hybrid analytical approaches improve data usability and scalability for MRV, though further integration with irrigation behavior, management practices, and remote sensing would strengthen verification frameworks.

---
