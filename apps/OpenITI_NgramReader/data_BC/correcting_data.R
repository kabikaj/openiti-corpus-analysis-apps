library(tidyverse)

clean <- read_delim("/Users/romanov/Dropbox/_01_Projects/ADHFAIS_APPS/adhfais_app1_local_final/data_BC/OpenITI_CLEAN_final.tsv", delim = "\t")
clean_lite <- clean %>%
  select(BookTitle, URL, CLEAN) %>%
  mutate(CLEAN = str_replace_all(CLEAN, "MURKY", "NOT CLEAN")) %>%
  mutate(CLEAN_TEMP = ifelse(is.na(URL), paste0(CLEAN, " (NO LINK)"), paste0(CLEAN, " (LINK)"))) %>%
  mutate(URL = paste0('<a href="', URL, '" target="_blank">', CLEAN_TEMP, '</a>')) %>%
  select(-CLEAN_TEMP) %>%
  rename(bookURI = BookTitle)

metadata_books <- readRDS("/Users/romanov/Dropbox/_01_Projects/ADHFAIS_APPS/adhfais_app1_local_final/data_BC/metadata_books.rds")

# CAUGHT ONE UNCLEAN FILE
#metadata_books_upd <- metadata_books %>%
#  mutate(CLEAN = ifelse(bookURI == "0354IbnHibbanBusti.Salat", "NOT CLEAN", CLEAN))

#metadata_books_upd <- metadata_books %>%
#  left_join(clean_lite) %>%
#  select(-URL)

#saveRDS(metadata_books_upd, "/Users/romanov/Dropbox/_01_Projects/ADHFAIS_APPS/adhfais_app1_local_final/data_BC/metadata_books.rds")


metadata_books_urls <- metadata_books %>%
  left_join(clean_lite) %>%
  select(bookID, URL)


#saveRDS(metadata_books_urls, "/Users/romanov/Dropbox/_01_Projects/ADHFAIS_APPS/adhfais_app1_local_final/data_BC/metadata_books_urls.rds")


# # UPDATE METADATA AND ADD INFORMATION ON CLEAN/MURKY FILES:
# 
# clean %>% filter(CLEAN == "CLEAN") %>% select(tokens) %>% sum
# # 987471516
# 
# clean %>% filter(CLEAN != "CLEAN") %>% select(tokens) %>% sum
# # 60747703
# 
# total <- 987471516 + 60747703
# 987471516 / total
# # 0.9420468
# 60747703 / total
# 0.05795324
# 
# clean %>% filter(CLEAN == "CLEAN") %>% select(tokens) %>% nrow
# # 8055
# 
# clean %>% filter(CLEAN != "CLEAN") %>% select(tokens) %>% nrow
# # 407
# 
# totalTexts <- 8055+407
# 8055 / totalTexts
# # [1] 0.9519026
# 407/totalTexts
# # [1] 0.04809738


install.packages("magick")
library(magick)

# Read the image (replace with your image file path)
logo <- image_read("/Users/romanov/Dropbox/_EIS1600_Working/web_presence/logos/eis1600_logo_mixed_black_white_whiteBG.png")
#logo <- image_convert(logo, colors = 2)

# Resize the image to 300x300
logo <- image_resize(logo, "200x200")
logo <- image_transparent(logo, "white")

# Define the number of frames and the angle increment for the spin
n_frames <- 30
angle_increment <- 360 / n_frames

# Create a list to store the frames
frames <- vector("list", length = n_frames + 10) # 10 extra frames for the pause

# Create the frames by rotating the image
for (i in 1:n_frames) {
  angle <- i * angle_increment
  frame <- logo %>%
    image_background("none") %>%
    image_rotate(angle) %>%
    image_crop("200x200+0+0")
    #image_convert(colors = 2)
  frame <- image_transparent(frame, "white")
  frames[[i]] <- frame
}

# Add 10 extra frames of the original image to create a pause
for (i in (n_frames + 1):(n_frames + 10)) {
  frames[[i]] <- logo
}

# Combine the frames into an animated GIF
animation <- image_animate(image_join(frames), fps = 10)

# Optimize the GIF to reduce the file size
#animation <- image_quantize(animation, max = 2, colorspace = "rgb") # Adjust the number of colors as needed

# Write the animation to a file
image_write(animation, "/Users/romanov/Dropbox/_EIS1600_Working/web_presence/logos/spinning_logo.gif")


library(tidyverse)

df <- data.frame(original_column = c("apple", "banana", "cherry"))

df <- df %>%
  mutate(new_column = substr(original_column, start = 1, stop = 3) %>% 
           toupper())

print(df)


