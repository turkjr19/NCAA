import pandas as pd
import unicodedata

# Read the Excel file
df = pd.read_excel('ncaa_list_with_agents.xlsx')

# Function to remove accents
def remove_accents(text):
    if pd.isna(text):
        return text
    # Normalize to decomposed form (separates base letters from accents)
    # Then filter out combining characters (the accents)
    nfkd_form = unicodedata.normalize('NFKD', str(text))
    return ''.join([c for c in nfkd_form if not unicodedata.combining(c)])

# Replace the original column with cleaned names
df['Name'] = df['Name'].apply(remove_accents)

# Save back to Excel (overwrites original file)
df.to_excel('/Users/clair/Documents/hockey/elite/ncaa/cleaned_names.xlsx', index=False)

print("Names cleaned successfully!")